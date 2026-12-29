# Models updated in chunks against models fitted to all the data (2026-12-29)

**Question.** Is a model that takes in its data in chunks, with `bart_machine_update()`, as accurate as one fitted to all the data at once, and is it faster?

**Answer: typically as accurate, but it fails the rule that was set beforehand, in the first run and again in the repeat with the repaired update.** The rule (top of `study.R`) wants the upper end of the 95% interval of the mean
error ratio, chunks / full fit, below 1.01. In the repeat, at the burn-in of 50 that decides, the ratio in random order is 0.990 [0.963, 1.018]. The other two parts of the rule are met: no data set is clearly worse, and the coverage
changes by -0.002. Whether the function is released is open (ROADMAP.md).

## The repeat, of the update as it is now (`results/repeat.csv`)

Between the two runs the update changed: with the sparse prior its split probabilities start equal and stay so for 10 iterations ([`drift/`](drift/README.md)). The same 20 data sets, 20 replicates each with seeds that were not used before, 4 chains,
1,000 draws (1,500 for classes); all of this was committed before the run (22b6d59e). Error = RMSE of held-out y, or log loss. Below 1 is better than the full fit.

| | burn-in | error / full fit, mean [95% interval] | median | clearly worse | RMSE of the true f (simulated) | coverage of y, change | passes |
|---|---|---|---|---|---|---|---|
| random order, 2, 5 and 20 chunks | **50** | 0.990 [0.963, 1.018] | 1.001 | none | 1.012 [0.996, 1.028] | -0.002 | **no** |
| | 25 | 0.988 [0.961, 1.016] | 1.001 | none | 1.012 [0.996, 1.028] | -0.002 | no |
| in the order of a predictor, 5 chunks | 50 | 0.991 [0.969, 1.014] | 1.000 | none | 1.012 [0.994, 1.030] | -0.001 | no |
| | 25 | 0.990 [0.969, 1.012] | 1.001 | none | 1.009 [0.992, 1.028] | +0.001 | no |
| from scratch with a short burn-in | 50 | 1.007 [0.986, 1.029] | | `concrete`, `parkinsons` | 0.992 [0.969, 1.015] | +0.007 | no |

- **Why it fails: one data set makes the interval wide.** `parkinsons` is at 0.77 (random order, burn-in 50), the other 19 between 0.996 and 1.020: `ionosphere` 1.020, `automobile` 1.014, `concrete` 1.013, `friedman_correlated` 1.010.
  Looked at afterwards, and so no test: without `parkinsons` the ratio is 1.004 [1.0005, 1.007] in random order and 1.002 [0.998, 1.006] with drift. So an update typically costs a few tenths of a percent, and does not gain.
- **By number of chunks** (burn-in 50): 0.991 [0.976, 1.006] with 2, 0.993 [0.964, 1.022] with 5, 0.986 [0.941, 1.032] with 20. With 2 chunks `concrete` is clearly worse (1.028). The RMSE of f grows with the number of chunks: 0.992, 1.011, 1.034.
- **The coverage falls with the number of chunks**, which the change of -0.002 over all of them hides. Change from the full fit of the coverage of 95% intervals, random order, burn-in 50, mean over the data sets [95% interval]:

  | | 2 chunks | 5 | 20 |
  |---|---|---|---|
  | prediction intervals of y (regression) | +0.002 [0.000, 0.004] | -0.002 [-0.004, 0.000] | -0.008 [-0.013, -0.003] |
  | credible intervals of f (simulated) | 0.000 [-0.002, 0.003] | -0.006 [-0.011, 0.000] | -0.014 [-0.024, -0.003] |

  Fits from scratch with as many iterations as 20 chunks lose more (-0.015 for y). The credible intervals of f cover 0.979 on average in the full fits and 0.965 after 20 chunks, but less than 0.95 on Friedman's function: 0.933 at n = 3,000,
  0.938 with correlated predictors, 0.944 with 100 predictors (0.974, 0.976 and 0.975 in the full fits).
- **The failure with drift is gone**: `few_of_many` is at 1.000, and its error of f at 1.010 (1.30 before).

### Against full fits with chains of equal length

A chunked model has run many more iterations than the full fit: 2, 5 and 20 chunks at a burn-in of 50 take 800, 1,700 and 6,200 iterations per chain in regression, the full fit 500. The control is a fit from scratch whose burn-in
makes up for that. It is reported apart from the rule.

| burn-in 50 | chunks / full fit | chunks / equal-length fit | median | clearly worse | RMSE of f | coverage, change |
|---|---|---|---|---|---|---|
| random order | 0.990 [0.963, 1.018] | 0.998 [0.989, 1.006] | 0.999 | `concrete` 1.056 | 0.985 [0.966, 1.004] | +0.007 |
| 2 chunks | 0.991 [0.976, 1.006] | 0.995 [0.985, 1.006] | 0.999 | `concrete` 1.049 | 0.985 [0.969, 1.002] | +0.005 |
| 5 chunks | 0.993 [0.964, 1.022] | 0.999 [0.989, 1.009] | 0.998 | `concrete` 1.071 | 0.985 [0.964, 1.006] | +0.007 |
| 20 chunks | 0.986 [0.941, 1.032] | 0.998 [0.989, 1.007] | 0.999 | `concrete` 1.050 | 0.984 [0.961, 1.007] | +0.007 |
| drift, 5 chunks | 0.991 [0.969, 1.014] | 0.997 [0.988, 1.007] | 0.999 | `concrete` 1.052 | 0.986 [0.959, 1.013] | +0.008 |

- **The gain on `parkinsons` is the length of the chain, not the update**: against fits of equal length the ratio is 0.99 (random order) and 1.04 (drift). The chains have not converged in any of them (R-hat of f 1.7 for the full fit, up to 2.2).
- **The loss on Friedman-like functions is also the length of the chain**: `friedman_3000` 1.009 against the full fit, 1.000 against the equal length.
- **`concrete` is the exception**: longer chains help there (0.95 with 20 chunks' length), and the updates get only part of that. Why was not studied.

### Time (`results/time_repeat.csv`)

One update with 20% new records, burn-in 50, against a full fit; 7 runs each, in random order, medians. Other jobs ran on the machine.

| | 1,000 records | 5,000 | 20,000 |
|---|---|---|---|
| 4 chains, regression | 0.79 | 0.65 | 0.62 |
| 4 chains, classification | 0.70 | 0.72 | 0.70 |
| 1 chain, regression | 0.89 | 0.84 | 0.87 |
| 1 chain, classification | 0.94 | 0.87 | 0.92 |

An update saves burn-in only: in regression 200 of 500 iterations per chain with 4 chains, and 200 of 1,250 with one. A whole sequence of updates takes longer than one full fit.

# The first run, of the update before the repair

It took the split probabilities over from the old trees. The mean ratio was 0.989, and the upper end 1.017 at a burn-in of 25 and 1.020 at 50; `few_of_many` failed with drift.

## Accuracy (`results/confirm.csv`)

20 data sets, 10 replicates each, 4 chains, 1,000 draws (1,500 for classes); error = RMSE of held-out y, or log loss. Ratios to the full fit; below 1 is better than the full fit.

| | burn-in | error, mean [95% interval] | clearly worse data sets | RMSE of the true f (simulated) | coverage of 95% intervals of y, change | passes |
|---|---|---|---|---|---|---|
| random order, 2, 5 and 20 chunks | 25 | 0.989 [0.961, 1.017] | none | 1.008 [0.984, 1.034] | -0.000 | no |
| | 50 | 0.989 [0.959, 1.020] | none | 1.012 [0.985, 1.040] | -0.001 | no |
| in the order of a predictor, 5 chunks | 25 | 0.987 [0.965, 1.011] | `few_of_many` | 1.039 [0.974, 1.109] | +0.001 | no |
| | 50 | 0.997 [0.979, 1.015] | none | 1.028 [0.969, 1.090] | +0.000 | no |
| the first of 5 chunks only, random order | | 1.240 [1.122, 1.371] | 19 of 20 | 1.860 [1.615, 2.142] | -0.007 | no |
| from scratch with a short burn-in | 25 | 1.005 [0.979, 1.031] | 3 | 0.992 [0.956, 1.030] | +0.011 | no |
| | 50 | 1.005 [0.986, 1.024] | 2 | 0.998 [0.974, 1.022] | +0.007 | no |

- **The burn-in hardly matters.** On the 7 data sets of the selection (`results/select.csv`, 12 replicates) 10, 25, 50 and 100 iterations gave the same accuracy. 25 was chosen there as the candidate before the confirmation ran.
- **The old trees help less than one would think**: a fit from scratch with a burn-in of 25 or 50 is nearly as accurate on average. It is clearly worse on `parkinsons` (1.24 and 1.17) and `concrete`, which need more iterations,
  and there the updates are much better.
- **Many updates act like a long burn-in.** After 20 chunks the RMSE of f is 1.030 of the full fit's (burn-in 25), and more on Friedman-like functions (1.11 at n = 3,000). A fit from scratch with a chain as long as these
  updates together loses more, 1.060, and on the same data sets (1.12). So this is the known loss of long chains on smooth functions (`../stationary_prior/`), not an effect of the updates.
  The coverage of the 95% intervals of f falls with it, from 0.980 to 0.965 (0.958 with the long chain).
- **Drift can hurt.** `few_of_many` has 200 predictors, 3 of which matter. With the chunks in the order of one of the three, the error of f is 36% larger than the full fit's at a burn-in of 25 and 30% at 50 (the RMSE of y 3.7% and
  2.8%). The cause is the sparse prior (the default): in the first chunk that
  predictor hardly varies, so the trees do not split on it, and the split probabilities that the update took over from them kept it out. Repaired since ([`drift/`](drift/README.md)).

## Time of the first run (`results/time.csv`)

One update with 20% new records, burn-in 50, against a full fit; 7 runs each, in random order, medians. Other jobs ran on the machine.

| | 1,000 records | 5,000 | 20,000 |
|---|---|---|---|
| 4 chains, regression | 0.73 | 0.62 | 0.63 |
| 4 chains, classification | 0.78 | 0.69 | 0.65 |
| 1 chain, regression | 0.97 | 0.85 | 0.84 |
| 1 chain, classification | 0.90 | 0.90 | 0.89 |

An update saves burn-in only: in regression 200 of 500 iterations per chain with 4 chains, and 200 of 1,250 with one.

## Files

`study.R` (accuracy; the rule is at its top), `time.R`, `analyze.R` (all the tables: `Rscript analyze.R results/confirm.csv`). The selection run was stopped after 12 of the planned 25 replicates because the machine was busy; that was
decided by the time, and it only chose the candidate. The four data sets `heavy_tails`, `uneven_noise`, `few_of_many` and `class_rare`, and `forestfires`, `automobile` and `waveform`, were added to the confirmation after a trial
of one replicate with other seeds, to have more data sets, before its real run.

The first run used the engine of commit 58a39ef3, the repeat that of 22b6d59e. The later fix (28c9c541) only refuses starting values that no chain could have drawn, so it does not change these results.
