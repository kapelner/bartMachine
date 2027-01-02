# Should the warm start score only some of the predictors?

`num_warm_start` draws every tree from its root and scores the split values of every predictor at every node. XBART (He and Hahn 2023) and stochtree can score a random part of them.
Question: does that make a warm start cheaper without a worse start, and is it worth an option? The prototype (`predictor_subset.patch`) reads environment variables; it is not in the package.

## The answer (2027-01-02)

**No, by the rule below: none of the ten variants passes the screen.** No code was added and the confirming half of the data was never fitted. Every one of them loses on `r_treemodel_high_p` (3 signals among 1,000 predictors), the data for which the warm start exists,
and the two that lose least are no better than `num_warm_start = 2`, which needs no code.

On p >= 100, against today's warm start with 5 iterations. Error ratios with their standard errors; time of a chain with 250 + 250 (classification 375) iterations:

| variant | error, real (13 families) | error, simulated (12 cells) | error, r_treemodel_high_p | time, real | time, simulated |
|---|---|---|---|---|---|
| no warm start | 1.138 (0.099) | 0.981 (0.017) | 3.71 (0.088) | 0.11 | 0.04 |
| another seed | 1.004 (0.005) | 1.001 (0.008) | 1.03 (0.100) | 1.00 | 1.00 |
| **today's with 2 iterations** | 1.016 (0.016) | 1.021 (0.013) | 1.19 (0.083) | 0.47 | 0.41 |
| p/3 per node | 1.037 (0.034) | 0.986 (0.006) | 1.54 (0.077) | 0.46 | 0.39 |
| p/3 per node, weighted | 1.010 (0.016) | 0.980 (0.007) | **1.21 (0.034)** | 0.45 | 0.38 |
| sqrt(p) per node | 1.096 (0.080) | 0.990 (0.016) | 2.78 (0.077) | 0.18 | 0.10 |
| sqrt(p) per node, weighted | 1.049 (0.040) | 0.981 (0.008) | 1.68 (0.065) | 0.18 | 0.11 |
| p/3 per tree | 1.054 (0.046) | 0.993 (0.011) | 1.79 (0.114) | 0.46 | 0.38 |
| p/3 per tree, weighted | 1.013 (0.018) | 0.983 (0.007) | **1.23 (0.114)** | 0.45 | 0.38 |
| sqrt(p) per tree | 1.112 (0.083) | 0.990 (0.016) | 2.92 (0.098) | 0.18 | 0.10 |
| sqrt(p) per tree, weighted | 1.081 (0.064) | 0.986 (0.013) | 2.21 (0.117) | 0.18 | 0.10 |
| sqrt(p) per node, weighted, all in the first iteration | 1.055 (0.045) | 0.986 (0.014) | 1.77 (0.096) | 0.35 | 0.28 |
| sqrt(p) per tree, weighted, all in the first iteration | 1.097 (0.074) | 0.995 (0.018) | 2.63 (0.091) | 0.35 | 0.28 |

Standard errors are of the logarithm of the ratio; those of r_treemodel_high_p are over its 6 splits.

- **The claim is right about time.** With p >= 100 the warm start takes about 90% of a chain's time, and scoring m of p predictors saves nearly in proportion: the warm start itself falls to 0.35-0.38 with p/3 and to 0.06-0.08 with sqrt(p).
- **It is wrong for the data that need a warm start.** RMSE on r_treemodel_high_p: none 6.49, today 1.77, 2 iterations 2.15, p/3 weighted 2.15 (per node) and 2.20 (per tree), sqrt(p) 2.96 to 5.10. A node rarely sees one of 3 signals among 1,000. Weights help, as in XBART, but do not make up for it.
- **The two best are as good as 2 iterations, and no faster.** Against `full2` on real data: 0.994 (0.013) and 0.997 (0.013) of the error at 0.97 of the time; they would have failed condition 5 as well. On simulated data they are better, 0.960 (0.018) and 0.963 (0.016), but there no warm start at all is as good (0.961, 0.020) and nine times as fast.
- **The verdict hangs on one data set.** Without r_treemodel_high_p (looked at after the results), sqrt(p) per node with weights has 1.009 (0.007) of the error, in a fifth of the time; no warm start has 1.031 (0.014) in a tenth of it. Somebody who wants a cheap start for dense signals could gain a little there.
  The limit of 1.10 on that data set was set beforehand, as it is what the warm start is for. On it, the two best are above 1.10 by 2.9 and 1.0 standard errors: the second could be chance, and then condition 5 decides.
- Coverage of y on the real regression data stays (0.941, all within 0.007). The median R-hat of f differs by at most 0.033 on real data, and every arm has R-hats near 1.5: 250 iterations of burn-in do not make 4 chains agree, with or without a warm start.
- Below p = 100 nothing changes beyond the noise: errors 0.987 to 0.998 (real) and 0.990 to 1.004 (simulated), and the warm start is short anyway (0.5 s and 0.09 s).

216 units, 3,024 fits, none failed, every error finite. In 25 fits (cnae_9, mfeat_pixel) an R-hat is not available; those two data sets are left out of the means of R-hat. GitHub runs: 53330573248 (the screen) and, before it, a trial of the scripts with one replicate and five arms (53325992524),
after which neither the rule nor an arm was changed. The same seed gave the same fit with 1, 2 and 3 threads in all arms, and without the environment variables the stored seeded fits are unchanged.

**What was not tested:** other numbers of warm iterations than 5 and 2, 200 trees, weights drawn from a Dirichlet distribution as in XBART (here they are 1 + the counts), and m between sqrt(p) and p/3.

**Files:** `datasets.csv` and `split.R` (data and halves), `fetch.R`, `setup.R`, `study.R`, `timing.R`, `analyze.R`, `predictor_subset.patch` (against 681fce7b), `workflow.yml` and `plan.json` (how it ran on GitHub), `results/` (every fit, the times, and all tables).
`Rscript calibration/warm_start_predictors/analyze.R calibration/warm_start_predictors/results screen 6` gives the tables again.

## The rule, written before any result of the study

**Arms**, all with 5 warm iterations unless said: `none`; `full5`, today's warm start; `again5`, the same with another seed (what noise does); `full2`, today's with 2 iterations, the saving that needs no code;
and ten candidates: m = p/3 (`third`) or sqrt(p) (`sqrt`) predictors, drawn anew for every node (`node`) or once for a tree (`tree`), uniformly or (`_w`) with weights 1 + the number of splits on the predictor in the present forest;
`_w1` with weights and the first iteration scoring all predictors.

**Data.** 36 real data sets, 28 of them with 100 to 1,776 predictors (corrected: "24" was a miscount, the list is as it was) (`datasets.csv`), at most 3,000 rows, a quarter held out; classification with several classes is the first half of them against the rest. Three simulated signals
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
