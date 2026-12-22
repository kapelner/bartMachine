# Do the tests of `check_assumption_independence()` keep their level, and do they find dependence?

`level_and_power.R` applies the seven tests of `check_assumption_independence()` (2.3.0) to the residuals of plain bartMachine fits (default settings, one
chain) of the mean `5 x1 + 3 x2`, with x1, x2, x3 uniform, the rows in a random time order, in groups of 10 and at coordinates in the unit
square. The noise is independent N(0, 1), or dependent with variance 1: AR(1) with coefficient 0.5 in time; a group effect with intraclass
correlation 0.2; or a Gaussian process on the coordinates (exponential covariance, range 0.2) for half of the variance. Under independence
all three structures are given, so that every test is run; otherwise only the structure of the dependence. 199 permutations for the
Durbin-Watson, group and Moran's I tests (8 nearest neighbours), 39 permuted fits for the BART tests. It ends with an error if a test
rejects independent noise clearly too often. Run it after any change to the tests.

## Results (2026-12-22)

Rejection rates at 5%: 200 data sets of independent noise for each n (standard error 1.5 points), 30 of each kind of dependence.

| test | structure | independent noise, n = 200 / 500 | its kind of dependence, n = 200 / 500 |
|---|---|---|---|
| Ljung-Box (lags 1 to 10) | order | 4.0 / 5.5% | AR(1): 100 / 100% |
| Durbin-Watson | order | 4.5 / 6.5% | AR(1): 100 / 100% |
| BART on the time | order | 4.5 / 4.5% | AR(1): 100 / 100% |
| intraclass correlation | groups | 4.0 / 3.5% | grouped: 97 / 100% |
| BART on the group | groups | 4.5 / 3.0% | grouped: 97 / 100% |
| Moran's I | coordinates | 6.5 / 2.5% | spatial: 100 / 100% |
| BART on the coordinates | coordinates | 1.5 / 5.0% | spatial: 97 / 100% |

Every test keeps its level: the permutation tests are exact, since independent residuals are exchangeable along any structure, and
Ljung-Box's chi-squared approximation holds at these n. The dependence of these designs is strong enough that every test finds it almost
always, so they do not rank the tests: how they compare on weaker dependence (an AR coefficient of 0.2, an intraclass correlation of 0.05)
has not been measured.
