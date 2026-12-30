# Does the centre of the prior of f matter for skewed responses?

bartMachine centres its prior of f at the midrange of y, stochtree at the mean. On `r_cpu` (n = 209, very skewed) stochtree with constant noise had 0.632 (0.104) of bartMachine's held-out RMSE (10 splits), and
the centre was suspected. **It is not the cause: the split values are. The centre makes no measurable difference on r_cpu, nor on 60 real data sets, and in simulations only with large k, much noise and few rows.
Recommendation: no option, no change of the default.**

Ratios are geometric means; standard errors in parentheses, over splits, replicates or data sets; 95% intervals in brackets. "Mean / midrange" is the error with the mean as the centre divided by that with the midrange: below 1, the mean is better.

## How
`engine.patch` adds a switch to the engine (`CF_CENTRE`: midrange, mean, median). With it off, results are bit-identical (`scripts/dev/run bit-identity`); with k = 1e6 the prediction is the chosen centre; on a symmetric response
two centres differ by 0.048 (RMS of the predictions), two seeds by 0.049 (`check.R`). stochtree gets the midrange by an edit of its R function (checked the same way), and bartMachine's split rule by giving it the ranks of the predictors.
Fits: r_cpu, 200 new splits x 44 settings; 9 simulations x 3 sizes x 40 replicates; 65 real data sets (30 of the repository, the 35 of OpenML-CTR23, of which 5 are in the repository too) x 20 splits, at most 1,000 training rows. The rule for a
recommendation (end of `analyze.R`) was committed (ccf7e33c) before any result. No fit of these failed.

## Theory: where could it matter?
f(x) has prior sd range / (2k), whatever the number of trees. The mean of y is 1.72 of these from the midrange on r_cpu at k = 2, 2.6 at k = 3, 4.3 at k = 5. It is always less than k; at k = 2, 21 of the 60 sets have at least 1
(`results/theory.txt`, `results/R.txt`). The mean is nearer to most rows, but farther from the extreme ones: on r_cpu the largest is 3.7 sds from the mean and 2 from the midrange. The data overrule a level that is off by 1-2 sds wherever they
say much, so an effect can be expected only with a large k, much noise and few rows, and that is where the simulations show one.

## r_cpu (sparse = FALSE, 200 trees, k = 2; `results/A.txt`, `results/extra.txt`)
| against bartMachine | RMSE | MAE | RMSE without the extreme rows (5% of all rows) |
|---|---|---|---|
| stochtree, same priors | 0.683 (0.021) [0.42, 1.12] | 0.672 (0.014) [0.48, 0.94] | 0.705 (0.025) [0.40, 1.25] |
| stochtree centred at the midrange | 0.690 (0.021) | 0.672 (0.014) | 0.702 (0.026) |
| stochtree with bartMachine's split values | 0.966 (0.020) | 0.939 (0.015) | 1.033 (0.029) |
| bartMachine centred at the mean | 1.034 (0.016) | 1.028 (0.014) | 1.030 (0.026) |
| bartMachine, another seed | 1.036 (0.018) | 1.024 (0.015) | 1.054 (0.028) |
| bartMachine, split values uniform over the node's range (`num_cuts = 10000`) | 0.707 (0.019) | 0.700 (0.013) | 0.713 (0.024) |
| `num_cuts = 100` | 0.733 (0.021) [0.46, 1.17] | 0.718 (0.015) [0.51, 1.00] | 0.721 (0.025) |
| `response_transform = "log"` | 0.786 (0.024) [0.48, 1.29] | 0.742 (0.016) [0.52, 1.06] | 0.806 (0.029) |
| log and `num_cuts = 10000` | 0.710 (0.029) | 0.646 (0.018) | 0.672 (0.026) |
| stochtree's defaults (at least 5 rows in a leaf, sampled leaf variance) | 2.091 (0.066) | 2.474 (0.060) | 2.231 (0.074) |

The standard errors are over splits of the same 209 rows. The intervals allow for that reuse (Nadeau and Bengio); by them the difference to stochtree is established for the MAE only. One row is 57% of the squared error on average.

- **The cause.** stochtree 0.4.5 draws a split value uniformly between the smallest and the largest value in the node (`MCMCGrowTreeOneIter`, `src/include/stochtree/tree_sampler.h`), so it belongs with dbarts, BayesTree and flexBART.
  The log ratio of -0.381 (0.030) is split values -0.340 (0.021), centre +0.022 (0.009), no change moves +0.030 (0.009), and -0.093 (0.017) that bartMachine with all of stochtree's settings does not reproduce (Shapley values of a 2 x 2 x 2 design).
  Of that rest about a third is left in chains of 5,000 + 2,500 iterations (ratio 0.966 (0.015)): mostly mixing.
- **The centre.** Over 15 pairs of settings that differ in nothing else (four kinds of split values and moves, `num_cuts = 100`, k = 1, 3, 5, 50 trees, sparse, long chains, stochtree, BART): RMSE 1.001 (0.005), MAE 1.006 (0.004). The +0.022 above
  comes from four of these pairs.
- **The scale of the leaves.** k = 1: 1.096 (0.021), k = 3: 0.993 (0.017), k = 5: 0.962 (0.018). **sigma^2.** The estimate that its prior is built on times 1/4: 1.045 (0.018), times 4: 0.972 (0.017); the packages had the same one.
- **Why earlier studies disagree about stochtree.** With its default of at least 5 rows in a leaf its RMSE is 3.09 (0.10) times that with 1; sampling the leaf variance changes nothing (1.001 (0.016)). The studies of 2026-12-16 ran stochtree at
  its defaults and found it worse than bartMachine; from 2026-12-21 the priors were matched, and it was better. So the entry on r_cpu in FINISHED.md, which lists stochtree with the packages whose cuts follow the data, is wrong on that point; its conclusion (the split values) holds.

## Real data (defaults, 200 trees, k = 2; `results/R.txt`, `results/extra.txt`): RMSE, mean / midrange
| skewness of y | data sets | ratio | best and worst data set |
|---|---|---|---|
| below -0.5 | 6 | 0.997 [0.995, 1.000] | 0.995, 1.000 |
| -0.5 to 0.5 | 28 | 1.005 [1.000, 1.010] | 0.996, 1.043 |
| 0.5 to 1.5 | 9 | 0.999 [0.994, 1.004] | 0.986, 1.011 |
| 1.5 to 3 | 8 | 0.993 [0.984, 1.003] | 0.970, 1.001 |
| above 3 | 9 | 1.010 [0.990, 1.031] | 0.993, 1.076 (r_cpu) |

| the sets of CTR23 that the repository does not have | all 30 | 13 with the mean at least 1 prior sd from the midrange |
|---|---|---|
| mean / midrange | 0.998 [0.996, 1.001] | 0.996 [0.991, 1.002] |
| two seeds of the midrange | 0.999 [0.997, 1.001] | 0.998 [0.994, 1.001] |
| k = 5 | 1.001 [0.999, 1.002] | 1.001 [0.996, 1.005] |
| k chosen by cross-validation, for either centre | 0.999 [0.995, 1.003] | 0.997 [0.988, 1.007] |
| 50 trees | 1.000 [0.996, 1.005] | 0.999 [0.989, 1.008] |
| median / midrange | 0.998 [0.994, 1.001] | 0.993 [0.985, 1.002] |
| log density, difference per row | 0.005 [0.001, 0.009] | 0.010 [0.002, 0.018] |

By the rule: keep the midrange (a gain of 1% was required), no option (2% on the skewed sets was required). The gain in the log density is real by its interval but tiny; the rule did not ask for it. The largest gain in RMSE,
0.970 (0.016) on auction_verification, did not repeat: 0.994 (0.007) on 80 new splits with three seeds each.

## Simulations (`results/S.txt`, `results/extra.txt`): RMSE of f, mean / midrange
Symmetric, skewed noise, log-normal signal (two), one-sided outliers, a rare jump, an upper bound, half zeros. Over the settings where the mean is at least 0.7 prior sds away: 0.995 (0.002) at k = 2, 0.993 (0.002) at k = 5, 0.985 (0.002) at k = 5
with 50 trees. The one place with a gain worth having: very skewed noise three times as large as the signal, at k = 5: 0.932 (0.014) for n = 100, 0.964 (0.007) for 250, 0.982 (0.007) for 1,000 (50 trees: 0.927, 0.939, 0.960).
There k = 5 instead of 2 lowers the error far more (0.81, 0.72, 0.68). At an upper bound the mean is worse by as much as 3% (n = 100, k = 5). The coverage of f changes by at most 0.3 points at k = 2; at k = 5 the mean adds as much as
6 points (half zeros, n = 100: 42% to 48%, still far too low).

## The better remedy for skewed responses
| new sets with the mean at least 1 prior sd from the midrange, against the default | RMSE | MAE | log density |
|---|---|---|---|
| `response_transform = "log"` (the 10 with y > 0) | 0.929 [0.825, 1.046] | 0.887 [0.791, 0.994] | higher on 10 of 10 |
| `num_cuts = 100` (13) | 1.007 [0.989, 1.025] | 1.002 [0.985, 1.020] | higher on 8 of 13 |

So the logarithm, if y > 0, but not blindly: the RMSE is 1.22 times the default's on superconductivity, and in the simulations 0.37-0.65 with a log-normal signal, 0.84 with outliers, and 1.07-1.6 with the others. The grid helps on r_cpu because
its *predictors* are heavy-tailed; for a skewed response as such it does nothing.

## Not measured
Classification, heteroskedastic, quantile, soft-split and the other additional models; more than 1,000 training rows; nu, q and the number of trees by cross-validation; stochtree and BART on other data than r_cpu; the cause of the last 3%
between stochtree and bartMachine in long chains.

## Files and runs
`lib.R` (a fit), `data.R`, `batches.R` (settings), `run.R`, `check.R`, `count.R`, `analyze.R`, `extra.R`, `theory.R`; `results/`: their output. `workflow.yml`, `plan.json`: how it ran on GitHub, from a temporary branch (deleted).
Runs 52796574280 (checks, trial; its shard of real data failed, as OpenML had changed its format), 52803236155 (8,800 results on r_cpu, 20,980 of simulations, 31,620 on real data, and 39,000 one-chain fits of the cross-validation),
52816825291 (480, auction_verification). The single fits (`runs/`, 19 MB) are not committed; they are artifacts of these runs while GitHub keeps them.
