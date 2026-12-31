# Why the 95% interval of the variance between groups covers too little (sim-grouped)

`sim-grouped` in `calibration/REPORT-extended.md`: 20 groups, intercepts b_g ~ N(0, 1), noise variance 1; the interval of tau^2
covers 1 in 0.82 (n = 500) and 0.77 (n = 2,000) of 100 replicates (standard error 0.04), and the posterior mean of tau^2 is 1.59
and 1.60. Run on 2026-12-28 and 29 with commit 875387b5 (engine 2.3.1; the development line is now 2.4.0). No engine code and no default
was changed for part 1. **Part 2** (below) builds the half-Cauchy prior proposed here as an option that is off by default, and tests it: it repairs
tau^2, but mixes too slowly with many small groups to become the default as it is. **Part 3** adds a step that makes it mix
three to thirteen times as well there; it still misses the rule for a default, narrowly.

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

* (Since done, in part 2.) The half-Cauchy was not sampled inside the engine, which could not do it then: its fits are the InvGamma(0.5, 0.05 s0) fits with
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

## Results

**The rule is not met, so the half-Cauchy stays an option and does not become the default as it is.** It repairs the interval of tau^2 and the predictions, and does no harm on real data, but it fails the rule on
mixing with 100 small groups. InvGamma(0.5, 0.05 s0) does not meet the rule either.

| rule | H, half-Cauchy | S, InvGamma(0.5, 0.05 s0) |
|---|---|---|
| 1 coverage of tau^2, regression | met: 0.917 to 0.965 in 11 designs | **not met**: 0.885 (0.023) with 5 groups and tau^2 = 4 |
| 2 predictions, regression | met: RMSE at most 0.06% above P's; intervals the same | met: at most 0.24% above |
| 3 mixing | **not met**: the largest R-hat of 100 predictions is 0.021 (0.005) above P's with 100 groups and tau^2 = 0.1, 0.036 (0.009) with tau^2 = 0, 0.013 (0.007) with 5 groups and tau^2 = 1, and 0.015 (0.003) with two classes, 100 groups and tau^2 = 0.1; the limit is 0.01. The parts on long chains are met | **not met**, narrowly: 0.013 (0.007) with tau^2 = 0 |
| 4 two classes and ordinal | **not met by the letter**: with two classes, 20 groups and tau^2 = 0.5 it covers 0.950, P 0.985, a difference of 0.035 where 0.03 is allowed. 0.950 is the nominal level: the rule should have asked for the distance from 0.95. RMSE met (at most 0.1% above) | the same: 0.920 |
| 5 real data | met | met |

### Regression (n = 500; 360 to 400 replicates with tau^2 = 0.1, else 200; standard errors in brackets; `compare.csv`)

| groups, tau^2 | coverage P | S | H | median width P | S | H | RMSE, S against P | H against P |
|---|---|---|---|---|---|---|---|---|
| 5, 0.1 | 0.000 | 0.917 (0.014) | 0.944 (0.012) | 5.87 | 0.87 | 1.01 | 0.0% (0.1) | 0.1% (0.1) |
| 5, 1 | 0.590 (0.035) | 0.960 (0.014) | 0.950 (0.015) | 8.40 | 3.69 | 5.39 | 0.2% (0.2) | 0.0% (0.2) |
| 5, 4 | 0.945 (0.016) | 0.885 (0.023) | 0.935 (0.017) | 15.6 | 11.3 | 15.9 | 0.0% (0.2) | -0.1% (0.2) |
| 20, 0.1 | 0.000 | 0.944 (0.012) | 0.917 (0.015) | 0.86 | 0.23 | 0.23 | -1.8% (0.2) | -1.3% (0.2) |
| 20, 1 | 0.795 (0.029) | 0.915 (0.020) | 0.930 (0.018) | 2.04 | 1.39 | 1.57 | 0.2% (0.2) | -0.2% (0.2) |
| 20, 4 | 0.955 (0.015) | 0.930 (0.018) | 0.950 (0.015) | 5.90 | 5.32 | 5.74 | -0.1% (0.2) | -0.2% (0.2) |
| 100, 0.1 | 0.000 | 0.927 (0.013) | 0.932 (0.013) | 0.28 | 0.18 | 0.20 | -5.5% (0.2) | -5.6% (0.2) |
| 100, 1 | 0.905 (0.021) | 0.955 (0.015) | 0.950 (0.015) | 0.79 | 0.73 | 0.74 | -0.2% (0.2) | 0.0% (0.2) |
| 100, 4 | 0.945 (0.016) | 0.960 (0.014) | 0.965 (0.013) | 2.46 | 2.41 | 2.46 | 0.2% (0.2) | 0.0% (0.2) |
| 100, none (0) | | | | 0.23 | 0.11 | 0.09 | -11.1% (0.2) | -13.8% (0.3) |
| 20, 0.1, n = 2,000 | 0.000 | 0.935 (0.017) | 0.930 (0.018) | 0.79 | 0.19 | 0.19 | -0.5% (0.2) | -0.3% (0.2) |
| 20, 1, n = 2,000 | 0.775 (0.030) | 0.945 (0.016) | 0.945 (0.016) | 2.02 | 1.42 | 1.62 | 0.1% (0.2) | 0.1% (0.2) |

The prediction intervals cover 0.944 to 0.949 with every prior, within 0.001 of each other; the credible intervals of f + b cover 0.976 to 0.989. The 95% intervals of the single
intercepts cover 0.93 to 0.95 with H where tau^2 = 0.1 (P 0.98 to 0.99, too wide), and too little with every prior where few groups have a large tau^2 (0.63 to 0.68 with 5 groups and tau^2 = 4): there the
mean of the intercepts trades off with the level of the trees.

### Mixing (`compare_mixing.csv`, `compare_long.csv`)

Chains of the study: 4, 1,000 draws in all. R-hat (split, of the ranks) and the bulk effective sample size are the same for tau^2, tau and its logarithm.

| design | share of fits with R-hat of tau^2 above 1.05: P | S | H | effective sample size of tau^2: P | S | H | largest R-hat of 100 predictions, median: P | S | H |
|---|---|---|---|---|---|---|---|---|---|
| 100 groups of 5, 0.1 | 5% | 75% | 95% | 246 | 51 | **14** | 1.29 | 1.30 | 1.31 |
| 100 groups of 5, 0 | 1% | 55% | 100% | 289 | 69 | 7 | 1.29 | 1.31 | 1.33 |
| 20 groups of 25, 0.1 | 0% | 3% | 43% | 705 | 261 | 88 | 1.32 | 1.32 | 1.32 |
| 5 groups of 100, 0.1 | 12% | 12% | 42% | 654 | 280 | 89 | 1.33 | 1.33 | 1.33 |
| 100 groups of 5, 1 | 5% | 14% | 13% | 245 | 192 | 178 | 1.31 | 1.30 | 1.31 |
| two classes, 100 groups of 10, 0.1 | 14% | 82% | 85% | 131 | 40 | 27 | 1.05 | 1.06 | 1.07 |

Is it harmful? **To the accuracy of the predictions, no; to the lower end of the interval of tau^2, yes; to R-hat of the predictions, a little.** Chains 20 times as long lower the RMSE by 2.8% (0.3) with H and by 2.7% (0.3)
with P (100 groups, 60 data sets), and by 2.9% and 3.4% (0.4 each) with 20 groups (40 data sets): that gain is of the trees. The coverage of tau^2 does not change (0.967 both; 0.825 both). But the
lower end of H's interval falls by a factor of 2.6 on average (exp(-0.94)) with 100 groups, so at the default length it is not a reliable number. The largest R-hat of
the predictions is above 1.25 with every prior, from the trees; H adds 0.02 to that.

**Would a known remedy help?** Yes for many small groups, by a simulation without BART (`remedy.R`: y - f and the noise variance known, 100 data sets; nothing of it is in the engine). Parameter expansion
(Gelman 2006), the same prior with b_g = xi eta_g, raises the median effective sample size of tau^2 from 33 to 276 (100 groups of 5, tau^2 = 0.1) and from 7 to 238 (tau^2 = 0); no fit, or 1%, has an R-hat above 1.05,
against 69% and 100%. So the slowness is mostly that of the intercepts and tau^2 drawn in turn. But with 5 groups of 100 records it is worse, 114 against 408. Interweaving, which does today's step and a rescaling step in
every sweep, is meant to have the better of both; it was not simulated. In the engine the trees slow tau^2 further (14, not 33, in the first design), so the gain there may be smaller.

### Two classes and ordinal responses (n = 1,000, 200 replicates; A = 1)

Today's fixed rate of 1 has the defect when the groups differ little, and hardly with tau^2 = 0.5:

| response, groups, tau^2 | coverage P | S | H | RMSE of the probabilities, S against P | H against P |
|---|---|---|---|---|---|
| two classes, 20, 0.1 | 0.160 (0.026) | 0.980 (0.010) | 0.955 (0.015) | -0.5% (0.3) | -0.2% (0.3) |
| two classes, 100, 0.1 | 0.255 (0.031) | 0.955 (0.015) | 0.930 (0.018) | -1.7% (0.2) | -1.4% (0.2) |
| two classes, 20, 0.5 | 0.985 (0.009) | 0.920 (0.019) | 0.950 (0.015) | 0.2% (0.2) | 0.1% (0.2) |
| two classes, 100, 0.5 | 0.945 (0.016) | 0.910 (0.020) | 0.940 (0.017) | 0.0% (0.1) | 0.1% (0.1) |
| 4 levels, 20, 0.1 | 0.110 (0.022) | 0.970 (0.012) | 0.945 (0.016) | -0.4% (0.2) | -0.1% (0.2) |
| 4 levels, 100, 0.1 | 0.245 (0.030) | 0.945 (0.016) | 0.930 (0.018) | -0.9% (0.2) | -0.8% (0.2) |
| 4 levels, 20, 0.5 | 0.965 (0.013) | 0.960 (0.014) | 0.965 (0.013) | -0.1% (0.2) | -0.4% (0.2) |
| 4 levels, 100, 0.5 | 0.915 (0.020) | 0.940 (0.017) | 0.925 (0.019) | -0.1% (0.1) | -0.1% (0.1) |

### Real data (5 times 10-fold cross-validation, the same folds; `real_data.csv`)

No prior is visibly better: the change against P is at most 0.13% on every data set. All data are from R packages under the GPL. The standard errors treat the 50 folds as independent, which repeated cross-validation makes too small.

| data (package) | records, groups | measure | P | S against P | H against P | coverage of prediction intervals P / S / H |
|---|---|---|---|---|---|---|
| nlschools (MASS) | 2,287, 133 classes | RMSE | 6.445 | -0.02% (0.02) | -0.02% (0.03) | 0.950 / 0.951 / 0.950 |
| MathAchieve (nlme) | 7,185, 160 schools | RMSE | 6.039 | 0.01% (0.01) | 0.01% (0.01) | 0.964 / 0.964 / 0.964 |
| Wages (plm) | 4,165, 595 persons | RMSE | 0.1674 | -0.04% (0.09) | -0.01% (0.12) | 0.950 / 0.949 / 0.948 |
| sleepstudy (lme4) | 180, 18 subjects | RMSE | 33.22 | 0.13% (0.08) | 0.10% (0.06) | 0.943 / 0.943 / 0.942 |
| ohio (geepack), two classes | 2,148, 537 children | log loss | 0.3438 | -0.05% (0.10) | 0.03% (0.11) | |
| soup (ordinal), 6 levels | 1,847, 185 respondents | log loss | 1.442 | -0.01% (0.04) | -0.01% (0.04) | |

### Is the option right?

* `exact_tau.R` with the half-Cauchy: 32 chains of 200,000 draws put the exact quantiles of tau^2 at the right place to within 0.0009, largest |z| 1.6 of 14 (`exact_half_cauchy.csv`). With a deliberately wrong
  auxiliary draw (its shape 1/2 instead of 1) the same check gives |z| of 90 to 481 (`exact_half_cauchy_wrong.csv`).
* `cpp_tests/test_augment.cpp`: with weights of 0 the draws of tau must follow its prior, whose quantiles are known. The wrong version fails 10 of its comparisons.
* Off, nothing changes: `scripts/dev/run bit-identity 875387b5 tree` finds no difference, with new fits with random intercepts for a regression, two classes and an ordinal response. No random number is drawn for the
  option when it is off.

### Against the predictions

Right: the coverage of H, the gain of 5% with 100 groups of 5, the slow mixing, nothing on the real data. Wrong: I expected the defect with two classes and tau^2 = 0.1 to be milder (coverage of 0.3 to 0.7; it is 0.11 to
0.26), and R-hat of the predictions to be the same as P's.

### Recommendation

An option now, not the default. The prior itself is good enough; what is in the way is how it is sampled. The next step would be to build interweaving (or expansion) for it, about one more pass over the groups per sweep, and to repeat the mixing designs; if rule 3 is then met, the half-Cauchy
is my proposal for the default. Rule 4 should then be judged by the distance from 0.95. Until then, a user who wants tau^2 itself, or has many small groups that differ little, gains from the option, with longer chains
(`thin`) if the lower end of the interval matters.

If it becomes a public option, one argument would do: `random_intercepts_prior = c("inverse-gamma", "half-cauchy")`, after `random_intercepts`, without a scale (it is sqrt(s0), and 1 for classes), the
same in all 13 languages; the model must keep it, so that refits have it too, as the experimental option does.

### Doubts, and what was not run

* 360 and 372 instead of 400 replicates in two designs (the time limit of a chunk). H covers 0.917 (0.015) with 20 groups and tau^2 = 0.1, somewhat below 0.95; longer chains do not change it.
* With tau^2 = 0 no interval of a positive parameter can cover, so that design is about the predictions only.
* A = sqrt(s0) follows the residual variance of a linear regression, which also holds the nonlinear part of f. It was not varied here; the reference without BART says that a half-t3 or a uniform prior would do the same from 20 groups on.
* `predict()` of a new group adds tau^2 to the variance; its intervals were not studied. Nor were groups of very different sizes, quantile models and models with a linear part, though all of them use the same draw.

| file of part 2 | what |
|---|---|
| `compare.R`, `compare_tables.R` | the fits with the three priors on the same data, and the tables |
| `compare.csv`, `compare_mixing.csv`, `compare_long.csv` | coverage and predictions; R-hat and effective sample sizes; the long chains |
| `real_data.R`, `real_data.csv` | the cross-validation |
| `exact_half_cauchy.csv`, `exact_half_cauchy_wrong.csv` | the exact check, and of the wrong version |
| `remedy.R`, `remedy.csv` | the simulation of parameter expansion, without BART |

Gelman, A. (2006). Prior distributions for variance parameters in hierarchical models. Bayesian Analysis 1(3), 515-534.
Wand, M. P., Ormerod, J. T., Padoan, S. A. and Frühwirth, R. (2011). Mean field variational Bayes for elaborate distributions. Bayesian Analysis 6(4), 847-900.

---

# Part 3: a second step for the half-Cauchy prior, so that tau^2 mixes

## First, without BART (`interweaving.R`, 200 data sets a design, y - f and the noise variance known)

Median effective sample size of tau^2 of 1,000 draws (4 chains), and in brackets the share of the runs with R-hat above 1.05:

| groups x records, tau^2 | part 2's sweep | parameter expansion | non-centred alone | **interwoven** |
|---|---|---|---|---|
| 100 x 5, 0.1 | 40 (0.70) | 289 (0.03) | 238 (0.02) | **310 (0.00)** |
| 100 x 5, 0 | 7 (0.99) | 247 (0.01) | 228 (0.03) | **247 (0.01)** |
| 100 x 5, 1 | 531 (0.00) | 904 (0.00) | 170 (0.04) | **930 (0.00)** |
| 100 of 1 to 17, 0.1 | 50 (0.66) | 342 (0.00) | 264 (0.00) | **360 (0.00)** |
| 20 x 25, 0.1 | 303 (0.07) | 535 (0.00) | 247 (0.02) | **737 (0.00)** |
| 20 x 25, 0.01 | 16 (0.88) | 385 (0.00) | 321 (0.00) | **397 (0.00)** |
| 5 x 100, 0.1 | 404 (0.05) | 123 (0.25) | 73 (0.49) | **578 (0.00)** |
| 5 x 100, 0 | 48 (0.67) | 590 (0.00) | 505 (0.00) | **667 (0.00)** |
| 5 x 100, 1 | 667 (0.01) | 58 (0.53) | 10 (0.98) | **705 (0.00)** |
| 5 x 100, 4 | 827 (0.00) | 207 (0.28) | 6 (1.00) | **846 (0.00)** |

Interweaving is as good as the best of the others or better in every design, so it is what is built. All of them have the same posterior medians. Today's default prior, InvGamma(1, s0), does not need it: a
step of this kind (Metropolis-Hastings there) leaves its effective sample size within 7% in 9 designs and raises it from 596 to 879 in one (100 x 5, tau^2 = 1), as that prior keeps tau^2 away from 0.

## The step

Everything else fixed, y*_i less the trees, the linear part and a second forest's effect is b_g + e_i, e_i normal with the variance 1 / p_i. The sweep of part 2 draws the b_g given tau, then tau given the b_g.
A small tau hardly moves given the b_g. The added step (interweaving: Yu and Meng 2011) draws tau again, given eta_g = b_g / tau. With the half-Cauchy as tau = |xi|, xi | w ~ N(0, A^2 w), w ~
InvGamma(1/2, 1/2), and eta_g ~ N(0, 1) independent of xi, the model is y*_i - ... = xi eta_g + e_i, a regression through the origin:

* w | xi ~ InvGamma(1, 1/2 + xi^2 / (2 A^2));
* xi | eta, w ~ N(M / Q, 1 / Q), Q = sum_g P_g eta_g^2 + 1 / (A^2 w), M = sum_g S_g eta_g, with P_g = sum p_i and S_g = sum p_i (y*_i - ...) over the records of group g.

(tau, b) are the same for (xi, eta) and (-xi, -eta), which have the same density, so starting from xi = tau > 0 is right, and a negative draw is taken as it is. With r = xi_new / tau the step is: b_g becomes r b_g, tau^2 becomes r^2 tau^2, r ~ N(m, 1 / q),
q = sum_g P_g b_g^2 + tau^2 / (A^2 w), m = sum_g S_g b_g / q. Nothing is divided by a small tau. P_g and S_g are there already from the draw of the b_g, so the step costs two random numbers and a pass over the *groups*, none over the records.

What the model has beyond a plain random-intercept model:

* **Trees, linear part, second forests**: held fixed in the step, as in the draw of the b_g.
* **Weights, heteroskedastic noise**: in p_i. **Censored, two classes, ordinal**: y* is the latent response, drawn before; the noise of the latent response is 1. **Quantile models**: y* and p_i given the latent weights v_i, as for the b_g. In all of them the step
  uses exactly the conditional normal model that the draw of the b_g uses, so it is valid wherever that is. Each is tested against long chains without the step (`additions_check.R`, and in `cpp_tests/test_augment.cpp`, with the treatment forest). The cloglog
  link and nonparametric errors have no random intercepts. **Found on the way:** with fixed case weights (`Augmentation::weights`) and a sigma^2 that is drawn, the two samplers give different posteriors. The reason is not the step:
  `Chain::sample_sigsq()` takes the plain sum of the squared residuals, not the weighted one, while everything else uses the variance sigma^2 / w_i, so there is no joint posterior that all draws belong to. `exact_check.R` has weights with a fixed sigma^2 only, which
  is right. No function of R or of the bindings sets these weights, so no user's result is wrong. (Since repaired: 2.4.0 draws sigma^2 with the weights.)
* **The mean of the intercepts against the level of the trees**: not touched. The step moves all b_g by one factor with the trees fixed; the slow exchange of a constant between the trees and few large intercepts stays as it is.

On only with the half-Cauchy (`options(bartMachine.experimental_group_prior = "half-cauchy")`); `"half-cauchy-plain"` is the prior without the step, for comparisons.

## The rule for part 3, written before the runs

H+ is the half-Cauchy with the step, H without it (part 2), P today's default. The same data sets and seeds as in part 2. H+ is good enough to become the default if all of these hold:

1. **tau^2, regression**: as in part 2: coverage plus 2 standard errors at least 0.93, none below 0.90.
2. **Predictions, regression**: as in part 2, against P.
3. **Mixing**: the clause of part 2 as amended there, not loosened: where R-hat of tau^2 is above 1.05 in more than 10% of the fits, the median over the fits of the largest R-hat of 100 predictions is at most 0.01 above P's, and chains 20 times as long
   change the RMSE by less than 1 percentage point more or less than P's and the coverage by less than 0.05 or 2 standard errors. *Added*: in the first design (100 groups of 5, tau^2 = 0.1) the lower end of the interval must be within a factor 1.25 of that of the long chains on average.
4. **Two classes and ordinal, corrected**: the RMSE of the probabilities at most 1% above P's; the coverage of tau^2 as in 1 (it was "not more than 0.03 below P's", which punished H for covering 0.95 where P covers 0.985).
5. **No loss against H**: in no design is the RMSE more than 0.5% above H's or the coverage lower by more than 2 standard errors of the paired difference and 0.02.
6. **Cost**: at most 2% of the time of a sweep.

Real data are not run again: H+ has H's posterior.

To make clause 3 less a matter of chance, the designs with 200 replicates in which it could apply (100 groups, tau^2 = 0; 5 groups, tau^2 = 1 and 4) get 400, with P on the new ones.

**Predictions.** 100 groups of 5, tau^2 = 0.1: effective sample size from 14 to about 50 to 150 (less than the 310 without BART: the trees move slowly too), R-hat above 1.05 in 5 to 40% of the fits instead of 95%. tau^2 = 0: from 7 to 60 to 150. 20 groups, 0.1: from 88 to
about 250. 5 groups with tau^2 of 1 and 4: hardly any change, as the level of the trees is what is slow there; if a clause fails it is clause 3 with 5 groups and tau^2 = 1. The lower end of the interval right to 10%. Coverage and
RMSE as H's. Cost not measurable.

## Results of part 3

**The rule is not met: clause 3 fails narrowly, and clause 6 in one extreme design. Everything else is met.** The step does what it is for: tau^2 mixes three times to thirteen times as well with many small groups, and the lower end of its interval is right at the
default length. By the rule the half-Cauchy with the step stays an option.

| clause | H+, the half-Cauchy with the step |
|---|---|
| 1 coverage of tau^2, regression | met: 0.925 to 0.965 in 11 designs |
| 2 predictions, regression | met: RMSE at most 0.40% (0.22) above P's (n = 2,000, tau^2 = 1), 5.4% (0.2) below with 100 groups of 5 and tau^2 = 0.1; prediction intervals within 0.002 |
| 3 mixing | **not met**: with 100 groups of 5 the largest R-hat of 100 predictions is 0.015 (0.006) above P's with tau^2 = 0.1 and 0.031 (0.005) with tau^2 = 0; the limit is 0.01. Met in the other designs in which it applies (5 groups; 20 groups, 0.1), on the long chains, and for the lower end of the interval (within a factor 0.89) |
| 4 two classes and ordinal | met: coverage 0.935 to 0.960; RMSE of the probabilities at most 0.2% above P's |
| 5 no loss against H | met: RMSE at most 0.35% (0.19) above H's, coverage at most 0.01 lower |
| 6 cost | met in three designs (-0.3% to 0.7% of a sweep, standard error 0.6 to 0.7); **not met** with 500 groups of one record and 50 trees: 3.9% (0.7), of which 1.4% is the prior without the step |

### Mixing before and after (the same data; `interwoven_mixing.csv`, `interwoven_long.csv`)

| design | R-hat of tau^2 above 1.05: P | H | H+ | effective sample size of tau^2: P | H | H+ | largest R-hat of 100 predictions: P | H | H+ |
|---|---|---|---|---|---|---|---|---|---|
| 100 groups of 5, 0.1 | 5% | 95% | 73% | 246 | 14 | 46 | 1.289 | 1.309 | 1.304 |
| 100 groups of 5, 0 | 1% | 100% | 41% | 280 | 7 | 95 | 1.293 | 1.334 | 1.325 |
| 100 groups of 1 to 17, 0.1 | 6% | 91% | 61% | 212 | 19 | 61 | 1.29 | 1.31 | 1.30 |
| 20 groups, 0.1 | 0% | 43% | 24% | 705 | 88 | 143 | 1.32 | 1.32 | 1.32 |
| 5 groups, 0.1 | 12% | 42% | 28% | 654 | 89 | 125 | 1.33 | 1.33 | 1.33 |
| 5 groups, 1 | 8% | 22% | 21% | 718 | 221 | 209 | 1.36 | 1.36 | 1.35 |
| 5 groups, 4 | 4% | 9% | 11% | 885 | 565 | 577 | 1.42 | 1.41 | 1.41 |
| two classes, 100 groups, 0.1 | 14% | 85% | 35% | 131 | 27 | 96 | 1.05 | 1.07 | 1.06 |
| two classes, 20 groups, 0.1 | 0% | 20% | 2% | 499 | 146 | 294 | 1.07 | 1.07 | 1.07 |
| ordinal, 100 groups, 0.1 | 4% | 54% | 6% | 194 | 71 | 205 | | | |
| ordinal, 20 groups, 0.1 | 0% | 3% | 0% | 602 | 279 | 471 | | | |
| median, 100 groups, 0.1 | 5% | 88% | 81% | 222 | 24 | 36 | 1.21 | 1.25 | 1.24 |
| median, 20 groups, 0.1 | 5% | 57% | 44% | 551 | 65 | 85 | 1.28 | 1.29 | 1.29 |

The lower end of the interval of tau^2, over that of chains 20 times as long (100 groups of 5, tau^2 = 0.1, 60 data sets): 2.56 times too high with H, 0.89 with H+. With 20 groups 1.28 and 1.02. The long chains lower the RMSE by 2.5% (0.2) with H+ and 2.7% (0.3) with P; with 20
groups by 2.4% (0.4) and 3.4% (0.4), a difference of 0.98 points where 1 is allowed.

In the engine the gain is smaller than without BART (46 against 310 in the first design): what is left is the slow exchange between the trees and the intercepts, which no step on (tau, b) alone can speed up.

### What does the excess of clause 3 mean? (`interwoven_known.csv`; thought of after the results, so it does not change the verdict)

R-hat of a prediction also depends on the posterior: P's intercepts vary more, as its tau^2 is too large, and this extra variation mixes fast and hides some of the slow mixing of the trees. So the same data were fitted with tau^2 all but fixed at the truth (0.01 for 0),
where nothing is left of its mixing:

| 100 groups of 5 | P | H | H+ | tau^2 fixed |
|---|---|---|---|---|
| tau^2 = 0.1: less P | 0 | 0.020 (0.005) | 0.015 (0.006) | 0.005 (0.005) |
| tau^2 = 0: less P | 0 | 0.040 (0.006) | 0.031 (0.005) | 0.041 (0.005) |

With tau^2 = 0 the excess is the posterior's and not that of the mixing: clause 3 asks for something there that no sampler could give. With tau^2 = 0.1 that explains a third at most (H+ is still 0.010 (0.006) above); the rest may be tau^2 or chance.

### Is the step right?

* The exact posterior of tau^2 in the small problem, 32 chains of 200,000 draws: largest |z| 0.74 of 14 (`exact_step.csv`). Two deliberately wrong versions fail: without the prior in the draw of r, |z| of 31 to 242; without rescaling the intercepts, 3.4 to 57 (`exact_step_wrong_*.csv`).
* With and without the step the same posterior (`additions_check.R`, 24 chains of 50,000 draws each) for a linear part, fixed weights with a fixed sigma^2, right censoring, a variance forest, a treatment forest, two classes, ordinal responses and two quantile models: largest |z| 2.9 of 110. Only fixed weights with a
  drawn sigma^2 differ (5.0), for the reason above.
* `"half-cauchy-plain"` gives part 2's draws again, bit for bit. Off, every seeded result is that of 875387b5 (`bit-identity`).

### Two things not studied before

* **Unequal groups** (40 of 1 record, 30 of 3, 20 of 10, 10 of 17; tau^2 = 0.1; 200 replicates): P covers 0, H+ 0.955 (0.015); the RMSE is 6.4% (0.3) lower than P's.
* **The median of a quantile model** with random intercepts (normal errors, tau^2 = 0.1, 150 replicates): P covers 0, H+ 0.973 (0.013) with 20 groups and 0.913 (0.023) with 100; the RMSE is 1.8% (0.2) and 5.4% (0.2) lower. The mixing gains least there.

### Against the predictions

Right: 5 groups unchanged, coverage and RMSE as H's, the lower end right to about 10%. Wrong: I expected R-hat above 1.05 in 5 to 40% of the fits in the first design (73%), an effective sample size of 50 to 150 (46), and about 250 with 20 groups (143); and the clause to fail with 5 groups if anywhere.

### Recommendation

An option, documented, with the step always on. By the rule not the default. The case for it all the same is accuracy: tau^2 is covered where P never covers it, and the RMSE is never visibly worse and up to 14% better. The case against is a tau^2 with an R-hat above 1.05 in most fits with many small groups that differ
little, about which `bart_machine_convergence_diagnostics()` says nothing today, as it does not look at tau^2. Whether 0.005 above a limit of my own making, on an R-hat of 1.29 that the trees cause, should decide it is for the user.

**What a change of the default would touch**

* *Seeded results*: every model with `random_intercepts`: regression (also with a linear part, a quantile, censoring, `response_transform = "log"`, `heteroskedastic = TRUE`), two classes and ordinal. No model without them, and no saved model.
* *Reference models* (`bindings/reference/`, with `SHA256SUMS`): `extended/` mixed, mixed_class, of_log_mixed (`.bart` and `.txt`); `ordinal/mixed.txt`; in `convergence/` mixed, mixed_rows, mixed_uneven, intercepts, mixed_class, of_log_mixed; in the checks' reference mixed, mixed_class and mixed_options. Written by
  `make_extended_reference.R`, `make_ordinal_reference.R`, `make_convergence_reference.R` and `make_checks_reference.R`.
* *Tests*: those that compare with these files, in all 13 languages (extended, checks, ordinal and convergence tests) and `cpp_tests/test_extended.py`, `test_checks.py`, `test_ordinal.py`. `test-fingerprints.R` has no model with random intercepts. The three groups fits of `scripts/dev/bit_identity_fits.R` will differ.
* *Documents*: `random_intercepts` in `R/R/bartMachine.R` and its Rd ("an inverse gamma prior on tau^2"), the comment in `bart_augment.h`, NEWS (a changed default and changed seeded results), `R/vignettes/bartMachine.Rnw` with its printed outputs (the schools example and the one of `get_linear_part()`), its HTML and the copy on the site,
  `bindings/vignette/r_outputs.txt` and the 13 languages' vignettes, `sim-grouped` in the calibration reports.
* *Code*: the vendored engines, nothing in the bindings' own code.

As an option it needs an argument (`random_intercepts_prior`, see part 2) in R and the 13 languages, the C interface and `bindings/parity.csv`, and changes no seeded result.

### Doubts, and what was not run

* The trees' own mixing sets the scale of R-hat here (1.3 to 1.7 for the worst of 100 predictions, with every prior). A longer burn-in would help all priors more than any step on tau^2.
* Real data were not run again: the posterior is that of part 2. The languages' tests (`test-lang`) were not run.
* The list above comes from searching the repository, not from making the change.

| file of part 3 | what |
|---|---|
| `interweaving.R`, `interweaving.csv` | the simulation without BART |
| `compare.R` (`PRIORS=interwoven`), `interwoven_tables.R`, `interwoven.csv`, `interwoven_mixing.csv`, `interwoven_long.csv`, `interwoven_known.csv` | the comparison |
| `additions_check.R`, `additions_check.csv` | with and without the step, for every other part of the model |
| `exact_step.csv`, `exact_step_wrong_*.csv` | the exact check, and of the wrong versions |
| `cost.R`, `cost.csv` | the time of a sweep |

Yu, Y. and Meng, X.-L. (2011). To center or not to center: that is not the question. Journal of Computational and Graphical Statistics 20(3), 531-570.

---

# Decision (2026-12-31)

**The maintainer decided that the half-Cauchy prior with the interweaving step is the default from 2.4.0 on**, for all kinds of response, knowing that the rule of part 3 is narrowly missed. The rule and its verdict above stay as they were written. The reasons: the
interval of tau^2 under the old prior never covers when the groups differ little; the predictions are never noticeably worse and up to 14% better; and 2.4.0 is the first 2.x on CRAN and the first release of the other languages, so that few users see a change.

* There is no way back to the inverse gamma prior: an argument for it would have to be documented and exist in all 13 languages, and no result here speaks for the old prior. The experimental option of parts 2 and 3 is gone.
* In the engine the scale is `Augmentation::group_scale_sq` (A^2), and `group_rescaling = false` leaves out the step, for the checks of the sampler only.
* `bart_machine_convergence_diagnostics()` now reports R-hat, the effective sample sizes and Geweke's z of tau^2 (`tau_sq`), as it can mix slowly with many small groups that differ little.
* `exact_tau.R`, `additions_check.R`, `reference.R`, `remedy.R` and `interweaving.R` run with the present engine (`exact_tau.R` has the half-Cauchy only; the checks of the inverse gamma prior are in part 1). `fits.R`, `compare.R`, `real_data.R`, `cost.R` and `rbart.R` compare with the
  old prior or need the experimental option: run them with an install of commit 0b91ddba (`scripts/dev/run install LIB 0b91ddba`).
