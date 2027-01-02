# Prediction intervals with a noise variance of each row's own are faster

## NEWS: Other
* `calc_prediction_intervals()` of models whose noise variance differs between rows or draws by row (`heteroskedastic = TRUE` and other additions to the sampler) finds the ends in about a third of the time, with the same numbers bit for bit. (The trees are evaluated as before.)

## FINISHED: The other optimizations EDI did (after the SIMD step)
- [x] **The intervals of a mixture of normal distributions with different variances** (`mixture_intervals()` in `bart_augment.cpp`) take the distribution function from the vector kernel too, added up one by one as before. Every end needs about 10 values
      of it, after the search of `mixture_quantile()`, and these were computed one draw at a time. 256 rows and 1,000 draws on one core, old and new interleaved (15 ABBA blocks, on a busy machine): ratio 0.34 to 0.36 for four fits, the upper ends of the
      intervals 0.40 to 0.42; the same bits. A test compares them with the plain bisection that defines the ends.
- [x] **Counted and not built** (findings of the algorithm audit of 2027-01; 46 fits with 1,000 draws to 10 simulated and 6 real data sets, 50 and 200 trees, n = 30 to 20,000, with and without `sparse`, 4 of them heteroskedastic):
    - **A better start for `mixture_quantile()`.** It computes the distribution function 3.0 to 6.0 times per end of a 95% interval (mean of the fits 4.7, not about 4), and up to 29 times: every fourth step halves the bracket, also when the secant steps are converging.
      With the start of Cornish and Fisher, its density as the first slope, a bisection only when the steps do not shrink, and a stop by the product of the last two distances, it is 2.1 to 4.8 times (mean 3.1), at most 7, and the ends are within 1e-10 instead of
      3e-9 standard deviations. Exact intervals with one sigma^2 per draw, trees included: ratio 0.69 to 0.91. But their last digits change, so this needs a decision (branch `audit-prediction-speed-solver`). Cornish-Fisher alone, with the rest as it is, gives 4.0.
      A Newton or Halley step would need a kernel for the density and would still need the second value.
    - **Merging all equal trees of a position in `forest_of_mean()`**, not only neighbours: of the runs that are evaluated now, 65 to 82% are different trees (73 to 86% of their nodes). A prototype took 0.78 to 0.89 of the time for 20,480 rows and about the same for 1,024. Every predicted
      mean changes in its last digits, which does not pay.
    - **Labels of the last 2 structures of a position** in `ForestEvaluator`: 4 to 53% of the trees need new labels instead of 5 to 57%, and a prototype (the same bits) was not faster (ratio 1.00 to 1.12).
