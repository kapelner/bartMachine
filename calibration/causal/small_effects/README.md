# The sparse prior and small average effects in bart_machine_causal()

Why `sparse = FALSE` is the default of `bart_machine_causal()` (the s-learner), while every other model has `sparse = TRUE`: the sparse
Dirichlet prior learns which columns to split on, the treatment is one of them, and when its effect is small it can get little of the prior's weight. The
average effect is then shrunk towards 0.

## Design

- 36 settings of 100 data sets each, the product of
  - three ways of assigning the treatment and surfaces: `randomized` (Friedman's function, a coin flip), `confounded` (a nonlinear surface,
    treatment probability Phi(-0.2 + 0.6 x1 - 0.4 x2)) and `targeted` (the same surface, the probability rises with the expected response);
  - an average effect of 0, 0.5 (both the same for every unit) or 1.5 (from 1 to 2, by x5);
  - n = 200 or 500;
  - p = 5 or 20 covariates (15 of the 20 are noise).
- The noise has standard deviation 1. Each data set is fitted 4 times: `sparse` TRUE and FALSE, each with the estimated propensity score (the
  default) and with `propensity = FALSE`; 14,400 fits. Everything else is at its default (50 trees, 250 iterations of burn-in, 1,000 draws), but with 4
  chains on any machine. `sparse` applies to both models, that of the response and that of the propensity score.
- The truth is the average effect of the sample. Intervals are the central 95% intervals of the posterior draws of the ATE; "found" is the share of
  the data sets whose interval excludes 0.
- Library: commit 84a3c1d317537231da582dbcc8eb0e4b238d3e25 without local edits, 2026-12-23. Its `bartMachine/src` and `bartMachine/R` are those of the branch
  v2.3.0.

## Results

With the estimated propensity score. **Every row is an average over 12 settings** (3 assignments x 2 n x 2 p; 1,200 data sets); standard errors of the
bias in parentheses. The difference of the biases is paired by data set.

| effect | sparse | bias (SE) | RMSE | coverage | found | PEHE | bias, TRUE minus FALSE (SE) |
|---|---|---|---|---|---|---|---|
| 0 | TRUE | +0.016 (0.003) | 0.112 | 0.992 | 0.008 | 0.113 | -0.009 (0.003) |
| 0 | FALSE | +0.025 (0.005) | 0.176 | 0.964 | 0.036 | 0.206 | |
| 0.5 | TRUE | -0.060 (0.006) | 0.211 | 0.924 | 0.516 | 0.221 | -0.050 (0.003) |
| 0.5 | FALSE | -0.010 (0.005) | 0.185 | 0.951 | 0.727 | 0.221 | |
| 1.5 | TRUE | -0.014 (0.005) | 0.177 | 0.959 | 0.998 | 0.319 | +0.005 (0.003) |
| 1.5 | FALSE | -0.019 (0.006) | 0.190 | 0.953 | 1.000 | 0.320 | |

PEHE: the root mean squared error of the individual effects.

**The worst single setting for the sparse prior** (not an average over settings; 100 data sets): `randomized`, effect 0.5, n = 200, p = 20.

| sparse | bias (SE) | RMSE | coverage | found |
|---|---|---|---|---|
| TRUE | -0.247 (0.023) | 0.340 | 0.83 | 0.06 |
| FALSE | -0.082 (0.024) | 0.256 | 0.97 | 0.19 |

The paired difference of these biases is -0.166 (0.018): the sparse prior loses half of the effect.

What it shows:

- For an effect of 0.5, the sparse prior shrinks the ATE, covers less than it says and misses the effect more often.
- Without an effect it is the more accurate one (RMSE 0.112 against 0.176), as shrinking to 0 is then right, and slightly so for effects of 1.5 (0.177
  against 0.190). Someone who expects no effect, or a large one, can set `sparse = TRUE`.
- Under targeted selection the uniform prior has the larger bias upwards (effect 0: +0.095 against +0.048; both averages over 4 settings, 400 data
  sets). Without the propensity score this is much worse for either prior, and worst without the sparse one (effect 0.5: bias +0.219 against
  +0.151, coverage 0.72 against 0.82, same averages): keep `propensity = TRUE`.

Not covered: binary responses, and the Bayesian causal forest (`bart_machine_bcf()`, `method = "bcf"`), which has no `sparse` argument and is unchanged.

## Files

`run_study.R` simulates and fits, `summary.R` makes `summary.txt`, which has all the tables, by setting too. The raw results are not kept in the
repository. To run it again, with `R_LIBS` a private library:

```sh
mkdir -p out && scripts/dev/compute_slot.sh --threads 1 Rscript calibration/causal/small_effects/run_study.R 1 100 out
Rscript calibration/causal/small_effects/summary.R out > calibration/causal/small_effects/summary.txt
```

(About 2 hours on one core; ranges of replicates can run side by side.)
