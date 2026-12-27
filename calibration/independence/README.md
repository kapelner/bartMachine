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
always, so they do not rank the tests; the weaker designs below do.

## Power on weaker dependence (2026-12-22)

`Rscript level_and_power.R <library> 0 0 6 1000` (about an hour with 6 threads): 1000 data sets per design and n, the same ones for every
test of a structure; everything else as above. The designs were chosen before seeing any result: AR(1) with coefficient 0.2 (2.5 times
smaller than above), intraclass correlation 0.05 (4 times smaller), and the same Gaussian process with its share of the variance smaller by
those two factors, 0.2 and 0.125 instead of 0.5. Rejection rates at 5%, with their Monte Carlo standard errors:

| test | weaker dependence | n = 200 | n = 500 |
|---|---|---|---|
| Durbin-Watson | AR(1), coefficient 0.2 | **72.6%** (1.4) | **98.6%** (0.4) |
| Ljung-Box (lags 1 to 10) | AR(1), coefficient 0.2 | 35.8% (1.5) | 83.5% (1.2) |
| BART on the time | AR(1), coefficient 0.2 | 44.5% (1.6) | 59.0% (1.6) |
| intraclass correlation | groups, correlation 0.05 | **32.0%** (1.5) | **63.3%** (1.5) |
| BART on the group | groups, correlation 0.05 | 28.3% (1.4) | 55.1% (1.6) |
| Moran's I | spatial, share 0.2 | **75.1%** (1.4) | **98.4%** (0.4) |
| BART on the coordinates | spatial, share 0.2 | 61.8% (1.5) | 93.9% (0.8) |
| Moran's I | spatial, share 0.125 | **47.5%** (1.6) | **84.8%** (1.1) |
| BART on the coordinates | spatial, share 0.125 | 34.3% (1.5) | 76.1% (1.3) |

Differences in power on the same data sets, in points (standard error):

| first minus second | design | n = 200 | n = 500 |
|---|---|---|---|
| Durbin-Watson - Ljung-Box | AR(1) | 36.8 (1.7) | 15.1 (1.2) |
| Durbin-Watson - BART on the time | AR(1) | 28.1 (1.7) | 39.6 (1.6) |
| Ljung-Box - BART on the time | AR(1) | -8.7 (1.9) | 24.5 (1.6) |
| intraclass correlation - BART on the group | groups | 3.7 (1.1) | 8.2 (1.2) |
| Moran's I - BART on the coordinates | spatial, share 0.2 | 13.3 (1.5) | 4.5 (0.7) |
| Moran's I - BART on the coordinates | spatial, share 0.125 | 13.2 (1.5) | 8.7 (1.3) |

- **Order**: Durbin-Watson is clearly the most powerful for AR(1) noise, as expected: it looks at lag 1, where most of this dependence is,
  while Ljung-Box spreads over 10 lags. Second place depends on n: BART on the time at n = 200, Ljung-Box at n = 500.
- **Groups**: the intraclass correlation is ahead, by little: at n = 200 the 3.7 points are more than Monte Carlo noise (p = 0.001) but small.
  Either test misses a correlation of 0.05 in more than a third of data sets at n = 500, so not rejecting does not rule it out.
- **Coordinates**: Moran's I is ahead at both n and both shares.

What the comparison does not separate:

- *Level.* On independent noise the rates above are 1.5 to 6.5%, each with a standard error of 1.5 points. The largest gap within a structure,
  Moran's I 6.5% against 1.5% for BART on the coordinates at n = 200, could be part of the difference of 13 points there, though both are
  permutation tests with a level of 5% in theory; at n = 500 the gap is the other way (2.5 against 5.0%) and Moran's I still leads. For groups the
  rates differ by at most 0.5 points.
- *Number of permutations.* These are the default settings: 39 permutations for the BART tests, 199 for the others. Fewer permutations cost
  power, so some of the BART tests' deficit, and perhaps all of the small one for groups, may come from this. It was not measured.
- *Shape.* AR(1) noise, equal groups and a stationary process are the alternatives that the classical tests are made for. The BART tests are meant
  for others too, such as a drift in time, which these designs do not contain: the ranking does not say that they are worse there.
