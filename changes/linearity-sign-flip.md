# linearity_test(): a sign-flip null in place of permuting the residuals, in every language

## NEWS: Corrections
* `linearity_test()` draws its null differently, which changes its p-values for a fixed seed. BART of the OLS residuals is now compared
  with BART of sign-flipped residuals: draw b is `(I - H) diag(s_b) r / sqrt(1 - h)`, with random signs `s_b`, the leverages `h` and the hat
  matrix `H` of the linear model. Before, the residuals were permuted. Each part fixes a flaw of the permutation null:
  * Under heteroskedastic noise, linear data were rejected too often: 10.5% at the 5% level for n = 500 in the calibration study. The signs
    keep each residual's size on its own record, which makes this a wild bootstrap (Wu 1986; Liu 1988; Mammen 1993) and a sign-flip test
    (Hemerik, Goeman & Finos 2020).
  * The test was conservative: at n = 100 it rejected 0% to 1.5% of linear data sets at the 5% level, and lost power. Permuted residuals were
    no longer orthogonal to the design, so BART could fit their linear trend. Taking residuals on the design again (Freedman & Lane 1983)
    and dividing by `sqrt(1 - h_i)` (Davidson & Flachaire 2008) remove both effects.

  In simulations with 100 data sets and 19 null draws, linear data were rejected in 5% (n = 100) and 3% (n = 500) of data sets. With noise
  whose sd rises threefold along a predictor, 7% and 8% were rejected. Power against the Friedman function at n = 100 doubled, from 20% to
  41%. With `lin_mod`, the projection uses `lin_mod`'s model matrix at `X`. The C interface has a new function, `bart_linearity_test()`.
  The C++ interface has `bart::linearity_test()`. Every language's linearity test now calls them.

## FINISHED: 2.3.0
- [x] linearity_test()'s null is a sign flip with leverage scaling and re-projection. Evidence:
  `calibration/investigate_signflip/signflip_big.R`, with 100 replications per cell, n = 100 and 500, B = 19, and a linear,
  heteroskedastic-linear and Friedman scenario. The size of the permutation null was 0.00 and 0.01, the sign flip's 0.05 and 0.03. Under
  heteroskedasticity the permutation rejected 0.02 and 0.08, the sign flip 0.07 and 0.08. Friedman power at n = 100 was 0.20 with
  permutations and 0.41 with sign flips. There are C++ tests of the leverages and of the null under heteroskedastic noise, an R test against
  `hatvalues()`, and language tests that compare with R.
