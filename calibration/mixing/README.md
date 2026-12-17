# Do other moves give more effective draws per second?

`compare_moves.R` fits five simulated problems with 4 chains (50 trees, 1,000 burn-in and 1,000 kept iterations each) and reports the bulk effective sample size and R-hat of f at 20 new records (median) and of
sigma^2, the time and the RMSE. The arms are lists of engine settings (`SETTINGS`).

## Split values drawn in proportion to their likelihood: not kept

`informed_splits.patch` (engine of 2.2.0 before the release) draws the predictor from the prior and the cut in proportion to its integrated likelihood. The Metropolis-Hastings ratio then has the mean of the likelihood
ratios over all cuts. It is exact (7 combinations of options pass `calibration/stationarity/exact_check.R`), but slow. Means over 3 data sets (`informed_splits.csv`):

| Problem | effective draws of f: default | informed | effective draws of f per second: default | informed |
|---|---|---|---|---|
| friedman_500 | 8.4 | 11.7 | 42 | 3.4 |
| friedman_5000 | 5.7 | 10.1 | 4.7 | 0.36 |
| friedman_p100 | 7.3 | 10.0 | 39 | 3.0 |
| low_noise | 5.0 | 5.8 | 21 | 1.2 |
| step | 105 | 227 | 369 | 35 |

With a grid of 30 cuts (`num_cuts`) it costs 5 to 6 times as much per iteration instead of 15 to 23 times, and still has 0.2 to 0.4 of the effective draws per second of the same grid without it. The step chooses a better cut but
still a blind predictor, and a tree update of the present sampler is so cheap that 5 to 20 blind ones beat one informed one.

## Interweaving for a sampled k: not kept

See `interweaving.txt` and FINISHED.md (2.2.0, "Sampling k").

## Grow-from-root warm start: kept as `num_warm_start`

`warm_start.R`; results in `warm_start_<number of split values scored>[_random]_cuts.csv`. A random part of the split values in every node, at most about 100, is better than a fixed part, and 30 are too few with 1,000 predictors.

## Annealed burn-in: not kept

The likelihood had the weight 0.3, 0.1 or 0.01 at the start, rising to 1 at 3/4 of the burn-in (that is, sigma^2 divided by it). RMSE, 5 splits, 250 burn-in iterations:

| Data | none | from 0.3 | from 0.1 | from 0.01 |
|---|---|---|---|---|
| r_pole | 9.73 | 9.83 | 9.85 | 10.25 |
| r_treemodel_high_p | 7.43 | 7.25 | 7.29 | 7.98 |
| Friedman, 250 x 200 | 2.09 | 2.09 | 2.08 | 2.11 |
| r_concretedata | 4.37 | 4.39 | 4.36 | 4.41 |

Friedman data with 10 predictors and r_wine_red: within 1%. With 1,000 iterations the differences are as small (`warm_start.R` with a patched sampler).

## Classification with a rare class

`rare_class.R`, results in `rare_class.txt`. With 20,000 records and 1% or 0.1% positives the level of the latent f has 7 to 8 effective draws of 4,000 and drifts down during the first hundreds of kept iterations; with 2,000 records 20 to 29.
`level_moves.patch` moves the level as a whole with the latent responses integrated out (a Newton proposal, accepted nearly always). It gives the level 1.5 to 5 times the effective draws, but takes 2.1 to 2.5 times as long, and f at
single records mixes as before, since that depends on the trees. Not kept. Moves of the latent responses themselves (Liu & Wu 1999) could do less, as every one must keep its sign.

## Moving a split value to a near one (Pratola's perturbation): not kept

`perturb.patch`, results in `perturb.csv` (all arms start with 5 grow-from-root sweeps; 1,000 burn-in and 2,000 kept iterations per chain). As half of the change steps, at any split node. It is exact (`exact_check.R` with
missing data and constraints too). R-hat of f falls from 1.35 to 1.20, 1.58 to 1.32, 1.44 to 1.34, 2.07 to 1.89 and 1.02 to 1.02, effective draws per iteration rise by 1.1x to 1.6x, and the time by 1.1x to 1.8x, so
effective draws per second are 1.13, 0.91, 1.06, 0.60 and 0.89 of those without. RMSE does not change.

## What is left to gain from better mixing

`gap_to_long_runs.csv`: `warm_start.R` with `ARMS='data.frame(warm = c(0, 5, 15, 15), burn = c(250, 250, 250, 20000), draws = c(1000, 1000, 1000, 80000))'`. RMSE at 500 records, 3 splits, 50 trees:

| Data | default | 5 sweeps | 15 sweeps | 15 sweeps, then 20,000 burn-in and 20,000 kept iterations per chain |
|---|---|---|---|---|
| r_treemodel_high_p | 7.05 | 1.30 | 1.40 | 1.40 |
| r_pole | 9.52 | 7.49 | 6.67 | 6.32 |
| Friedman, 250 x 200 | 2.13 | 2.07 | 2.05 | 1.95 |
| r_concretedata | 4.45 | 4.42 | 4.34 | 4.16 |
| Friedman, 1,000 x 10 | 1.154 | 1.150 | 1.167 | 1.174 |
| r_wine_red | 0.619 | 0.619 | 0.621 | 0.616 |
