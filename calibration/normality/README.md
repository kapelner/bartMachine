# Do the tests of `check_assumption_error_normality()` keep their level, and what do they find?

`level_and_power.R` applies the two tests of `check_assumption_error_normality()`, Shapiro-Wilk and the t-test of a zero mean, to the in-sample
residuals of plain bartMachine fits (default settings, one chain) of the mean `5 x1 + 3 x2`, with x1, x2, x3 uniform. The noise has mean 0 and variance
1 and is normal, or: t with 5 or 3 degrees of freedom, a centered chi-squared with 4 (skewed), normal with 5% of the rows at 4 times the standard
deviation (outliers), or uniform. BART's residuals are shrunk and dependent, so the same Shapiro-Wilk test is also applied to the noise itself, which a
user never sees: the difference is what the residuals cost. It ends with an error if a test of the residuals rejects normal noise clearly too often.

`.github/workflows/assumption-study.yml` runs it monthly and by hand, with the studies of `../heteroskedasticity/` and `../independence/`. Run it after
any change to the tests.

## Results (2026-12-23)

Rejection rates at 5% (run 51182481336 of the workflow, commit 12e4b97): 200 data sets of normal noise for each n (standard error 1.5 points), 100 of
each other noise (standard error at most 5 points).

| noise | Shapiro-Wilk on the residuals, n = 200 / 500 | on the noise itself, n = 200 / 500 |
|---|---|---|
| normal | 5.0 / 6.0% | 4.5 / 6.0% |
| t, 5 degrees of freedom | 69 / 95% | 80 / 97% |
| t, 3 degrees of freedom | 95 / 100% | 99 / 100% |
| skewed | 100 / 100% | 100 / 100% |
| 5% outliers | 92 / 100% | 96 / 100% |
| uniform | 98 / 100% | 100 / 100% |

- **Shapiro-Wilk keeps its level on in-sample residuals**, although they are shrunk and dependent, and loses little power against the test on the noise:
  at most 11 points, for mild heavy tails at n = 200.
- **The t-test of a zero mean never rejected**, in any of the 1,400 data sets: BART's in-sample residuals average almost exactly 0 by
  construction. Its p-value says nothing about the noise. (No design here has noise with a mean other than 0: a constant shift is part of the mean function.)
