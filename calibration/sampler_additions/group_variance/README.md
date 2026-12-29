# Why the 95% interval of the variance between groups covers too little (sim-grouped)

`sim-grouped` in `calibration/REPORT-extended.md`: 20 groups, intercepts b_g ~ N(0, 1), noise variance 1; the interval of tau^2
covers 1 in 0.82 (n = 500) and 0.77 (n = 2,000) of 100 replicates (standard error 0.04), and the posterior mean of tau^2 is 1.59
and 1.60.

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
