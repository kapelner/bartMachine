# The prior of the variance forest: should another `variance_prior_sd` than 1.5 be the default?

`variance_prior_sd` (2.4.0) is the prior standard deviation d of log s^2(x) of `heteroskedastic = TRUE`. It holds for any number m of variance trees: within 2% if m >= 2 d^2, less with
fewer (one tree at 1.5: 1.34). A priori s(x) is with a probability of about 95% within a factor of exp(d) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75, 1.35 for 0.3.

**By the rule fixed beforehand, 1.5 stays.** The rule is in the header of `analyze.R`, committed (5a89cbe1) before any fit; it was not changed. No value passed its first step. But on the data that were new to
the question 0.75 and 1 passed every criterion, and the case for 1 is better than the verdict sounds (below). The default is the maintainer's decision.

29,640 fits and 7,980 cross-validations on 78 problems (1,140 replicates or splits), none failed: run 52810432533 at 1072bb2e. The part "choice" (28 problems) has the simulations and the 10 real data sets that raised the
question, "confirm" (50) simulations of other shapes and the 32 other data sets of OpenML-CTR23. `results.txt` has all tables, `results_after.txt` what was computed after seeing them.

## What a value gives and costs
All 78 problems, 50 mean and 50 variance trees (the defaults), against 1.5; standard errors over problems in parentheses. The noisiest third: coverage of 95% prediction intervals of y where the noise varies, choice / confirm.

| | RMSE | RMSE, jumps of the mean | RMSE, 42 real data sets | RMSE lower in | log density x 100, trimmed mean / median | coverage of y in the noisiest third |
|---|---|---|---|---|---|---|
| 0.3 | 0.893 (0.022) | 0.584 (0.047) | 0.946 (0.013) | 59 of 78 | -5.6 / -4.9 | 91.7 / 92.3 |
| 0.5 | 0.916 (0.019) | 0.658 (0.052) | 0.959 (0.010) | 62 | -2.6 / -2.3 | 92.1 / 92.4 |
| 0.75 | 0.947 (0.013) | 0.770 (0.046) | 0.976 (0.008) | 65 | -1.1 / -0.7 | 92.8 / 92.8 |
| 1 | 0.969 (0.009) | 0.855 (0.034) | 0.987 (0.006) | 63 | -0.4 / -0.2 | 93.5 / 93.3 |
| **1.5** | 1 | 1 | 1 | | 0 | 94.2 / 93.9 |
| 2 | 1.012 (0.005) | 1.046 (0.026) | 1.006 (0.004) | 20 | 0.0 / 0.0 | 94.7 / 94.4 |
| constant variance | 0.889 (0.029) | 0.563 (0.051) | 0.935 (0.034) | 50 | -13.5 / -9.6 | 85.7 / 88.8 |

A smaller value predicts the mean better, mostly where groups of rows jump, and its intervals follow the noise less well: a steady exchange, with no value that is better in both. With constant noise nothing is
lost (0.992 (0.004) at 0.75), and f is covered better (97.3% against 96.3% on the first part). 200 mean trees show the same (0.942 (0.022) at 0.75 and 0.963 (0.015) at 1 on "confirm").

## The rule
| first part, 50 trees | benefit (1%, 2 se) | G1 log density | G2 noisiest third | G3 coverage of f | G4 worst RMSE |
|---|---|---|---|---|---|
| 0.3 | 0.857 (0.049) holds | -22.4 (13.3) fails | 2.2 points fails | holds | 1.069 cpu fails |
| 0.5 | 0.891 (0.042) holds | -22.4 (19.2) fails | 1.9 fails | holds | 1.122 cpu fails |
| 0.75 | 0.937 (0.030) holds | -11.5 (11.4) fails | 1.17, worst 3.5 fails | holds | 1.178 cpu fails |
| 1 | 0.972 (0.017) fails (1.7 se) | -2.6 (2.8) fails | 0.56 holds | holds | 1.176 cpu fails |
| 2 | 1.007 (0.007) fails | fails | holds | fails | fails |

On "confirm" 0.75 (RMSE 0.952 (0.013)) and 1 (0.967 (0.010)) pass every criterion, with 50 and with 200 trees; 0.3 and 0.5 fail G2.

- **G1 was a poor criterion.** The log density is unbounded, and single splits rule its mean, both ways: cpu (157 rows) counts against small values (-77 (41) at 1), and solar_flare against 1.5 itself. The
  verdict does not hang on it: without G1, 0.75 still fails G2 and G4, and 1 the benefit and G4.
- **What stops 1 is weak evidence**: the benefit misses two standard errors by little, and the 1.176 on cpu has a standard error of 0.157 over its 10 splits. To change the default for that after having seen the results would be
  choosing the rule by its result. Whoever wants 1 should fix a rule with a bounded score (a trimmed mean, or the CRPS) and at least 40 splits of the small data sets, and test 1 against 1.5 alone on data not used here.
- **1.5 can collapse.** On solar_flare, whose response is 0 in 83% of the rows, held-out responses have practically no density at 1.5 in 3 of 10 splits (2 with 200 trees) and at 2 in 8; at 1 and below this did not happen there. The
  likely reason, not examined, is that s(x) shrinks to almost 0 where all training responses are 0.

## Fewer variance trees
A value does the same with 20 and 5 trees, but less: the RMSE at 0.75 against 1.5 with the same trees is 0.947 (0.013), 0.962 (0.011) and 0.979 (0.006) with 50, 20 and 5. Five trees at 1.5 already give 0.983 (0.009).

## Cross-validating the value: not worthwhile
Choosing among the six values by the out-of-fold log density gains 0.9 (0.3) of log density over the best fixed value (1) on "confirm", less than the 1 asked for, with an RMSE of 0.991 (0.010). Choosing by the RMSE is no better than always 0.3 (1.009 (0.003)). A
`variance_prior_sd_cvs` would multiply the work by the number of values for that. A user who suspects that jumps are taken for noise can compare 0.5 with 1.5 by `k_fold_cv()`, which takes the argument.

## Not examined
Other `k`, `sample_k`, more than 2,000 rows, a change of `num_variance_trees` as the default, the two together chosen by cross-validation, models of log(y), chains until convergence (these are the default lengths).

Files: `fetch.R` (CTR23), `study.R`, `analyze.R` (the rule), `after.R`; `.github/workflows/variance-prior-sd-study.yml` runs them.
