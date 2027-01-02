# Should the warm start score only some of the predictors?

`num_warm_start` draws every tree from its root and scores the split values of every predictor at every node. XBART (He and Hahn 2023) and stochtree can score a random part of them.
Question: does that make a warm start cheaper without a worse start, and is it worth an option? The prototype (`predictor_subset.patch`) reads environment variables; it is not in the package.

## The rule, written before any result of the study

**Arms**, all with 5 warm iterations unless said: `none`; `full5`, today's warm start; `again5`, the same with another seed (what noise does); `full2`, today's with 2 iterations, the saving that needs no code;
and ten candidates: m = p/3 (`third`) or sqrt(p) (`sqrt`) predictors, drawn anew for every node (`node`) or once for a tree (`tree`), uniformly or (`_w`) with weights 1 + the number of splits on the predictor in the present forest;
`_w1` with weights and the first iteration scoring all predictors.

**Data.** 36 real data sets, 24 of them with 100 to 1,776 predictors (`datasets.csv`), at most 3,000 rows, a quarter held out; classification with several classes is the first half of them against the rest. Three simulated signals
(5 of p predictors matter, all matter a little, all are proxies of 10 factors), regression and classification, 1,000 rows, p from 10 to 1,000, and two cells with 5,000 rows. The families of real data were split at random into a screening and a confirming half
(`split.R`); r_treemodel_high_p, where the warm start helps most, is in both. New splits and seeds in the second half.

**Measures.** Error: RMSE of y (real) or f (simulated), root of the Brier score (real) or RMSE of P(y = 1) (simulated), as a ratio to `full5`: the geometric mean over replicates, then over data sets, families of data sets counting once,
with the standard error over families (real) or cells (simulated). Time: one chain with 250 iterations of burn-in and 250 draws (375 for classification), what a 4-core machine runs, alone on its machine, arms interleaved, the smallest of 3 rounds. Also coverage of 95% intervals
and the median R-hat of f at 50 training rows with 4 chains.

**Step 1, the screen** (6 replicates), on p >= 100. Out are candidates with an error ratio above 1.02 on the real or on the simulated data, above 1.10 on r_treemodel_high_p, or with a failed or non-finite fit.
Of the rest the one with the least time goes on; among those within 3% of it, the one with the smallest mean error ratio. If none is left, the answer is no.

**Step 2, the confirmation** (10 replicates) of that one candidate against `full5`, `again5`, `full2` and `none`. It passes if, on p >= 100, all of these hold:

1. Time of the whole fit: geometric mean ratio at most 0.80, and plus 2 SE at most 0.90, on the real data.
2. Error: the mean ratio plus 2 SE at most 1.02, on the real and on the simulated data.
3. No data set or cell with a ratio above 1.05 by more than 2 of its own standard errors.
4. Coverage of y not lower by more than 0.01 on the real regression data, and the median R-hat of f not higher by more than 0.01, in the mean.
5. It beats what needs no code: against `full2`, real data, either the time is at least 5% less and the error not higher by 2 SE, or the error is lower by 2 SE. 
6. No failed or non-finite fit.

What happens below p = 100 is reported and decides only from which p on it would be used.

Nothing had been fitted with the prototype when this was written.
