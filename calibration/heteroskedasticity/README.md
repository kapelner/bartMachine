# Do the tests of `check_assumption_homoskedasticity()` keep their level, and what do they find?

`level_and_power.R` applies the three tests of `check_assumption_homoskedasticity()` (2.3.0) to data whose noise has constant variance and to data with
four kinds of non-constant variance: the mean is `5 x1 + 3 x2`, x1, x2, x3 uniform, and the noise standard deviation is 1 (constant),
`0.5 + x1` (linear), `0.05 + 2.5 x1^2` (fan, the vignette's example), `0.2 + 2 |x1 - 0.5|` (U-shaped in x1, which is also in the mean) or
`0.2 + 2 |x3 - 0.5|` (U-shaped in x3, which is not). Plain bartMachine fits at the defaults, one chain; the BART test with 39 permutations.
It ends with an error if a test rejects constant variance clearly too often with the default residuals. Run it after any change to the tests.

## Which residuals (2026-12-21)

Rejection rates at 5% under constant variance, 200 data sets for each n (standard error 1.5 points):

| test | in-sample, n = 200 / 500 | out-of-fold, n = 200 / 500 |
|---|---|---|
| Breusch-Pagan (Koenker) | 5.0 / 4.5% | 8.0 / 8.0% |
| White (special form) | 6.5 / 7.5% | 7.0 / 9.0% |
| BART | 4.3% (n = 200, 400 data sets) | 13.5 / 10.5% |

Out-of-fold residuals were the first default, on the reasoning that in-sample residuals of BART are shrunk. They reject too often: the fold
models predict worse at the edges of the data, so the variance of their residuals changes with the predictors even when the noise's does not.
In-sample residuals keep the level, and are the default. On the true errors, which a permutation test sees as exchangeable, the BART test
rejected at 4.5% (400 data sets): the test itself is exact, and so is the omnibus `cov_importance_test()` it is built on, at 3.3-6.7% for a
Gaussian or a chi-squared response, with `sparse` on or off (150 data sets each; it was last calibrated in 2.1.0, before `sparse = TRUE` became
the default).

## Power, in-sample residuals (30 data sets per cell)

| variance | Breusch-Pagan, n = 200 / 500 | White | BART |
|---|---|---|---|
| fan | 100 / 100% | 100 / 100% | 83 / 100% |
| linear in x1 | 100 / 100% | 90 / 100% | 47 / 63% |
| U-shaped in x1 | 13 / 3% | 67 / 93% | 40 / 80% |
| U-shaped in x3 | 7 / 7% | 0 / 3% | 67 / 87% |

The tests complement each other. Breusch-Pagan sees variance that changes linearly with the predictors and nothing else. White's test sees
variance that follows the mean (in the U in x1 because the mean grows with x1, so that the square of the fitted value stands in for x1^2), and
nothing that does not. The BART test is the only one that finds a variance that depends on a predictor that is not in the mean, and finds the
others too, with less power where the linear tests fit the truth.

The scripts of the investigation that led here (the first runs with out-of-fold residuals, the level of the BART test on true errors and
residuals, the omnibus test with and without `sparse`) are in the git-ignored `calibration/investigate_hetero_vignette/`.
