# Models updated in chunks against models fitted to all the data (2026-12-29)

**Shelved on 2026-12-30: `bart_machine_update()` is not released. The reasons are in [`REPORT.md`](REPORT.md); this file has the studies.**

**Question.** Is a model that takes in its data in chunks, with `bart_machine_update()`, as accurate as one fitted to all the data at once, and is it faster?

**Answer: typically as accurate, but it fails the rule that was set beforehand, in the first run and again in the repeat with the repaired update.** The rule (top of `study.R`) wants the upper end of the 95% interval of the mean
error ratio, chunks / full fit, below 1.01. In the repeat, at the burn-in of 50 that decides, the ratio in random order is 0.990 [0.963, 1.018]. The other two parts of the rule are met: no data set is clearly worse, and the coverage
changes by -0.002. It was decided not to release the function.

## Is an update worth it?

**Against a fit from scratch at the defaults it saves about a third of the time. Against a fit from scratch with the same short burn-in of 50 it saves nothing**: it takes as long, needs more memory, and is as accurate in most
cases. What the old trees buy is accuracy where 250 iterations are far too few, which was the case in one or two of the 20 data sets.

| One update, 4 chains (burn-in 50) | against `bartMachine()` at its defaults | against `bartMachine(num_burn_in = 50)` |
|---|---|---|
| Time (`cost.R`: 1,000 to 100,000 rows, 10 and 200 predictors) | 0.60 to 0.76 | 0.96 to 1.10 |
| CPU time | 0.56 to 0.73 | 0.92 to 1.07 |
| Peak memory of the process, total | 1.00 to 1.12, and 1.29 to 1.38 with 200 predictors and 20,000 or 100,000 rows | the same |
| Error of y, 20 data sets, random order | 0.990 [0.963, 1.018], median 1.001 | 0.983 [0.939, 1.030], median 0.999; without `parkinsons` 1.005 [0.993, 1.017] |
| Error of the true f, 11 simulated data sets | 1.012 [0.996, 1.028] | 1.020 [0.990, 1.051] |
| Coverage of y / of f | -0.002 / -0.006 | -0.010 / -0.013 |
| Clearly better than it | `parkinsons` 0.77 | `parkinsons` 0.65, `concrete` 0.98 |
| Worse than it | `ionosphere` 1.02, `automobile` 1.01, `concrete` 1.01 (none clearly) | `forestfires` 1.10, `friedman_correlated` 1.01, `uneven_noise` 1.01 |

- **Worth it**: slow problems such as `parkinsons`, whose chains are far from converged after 250 iterations. There every update goes on from where the chains were. A long burn-in from scratch does the same, but has to be repeated for every batch.
- **Not worth it**: with one chain (0.84 to 0.94 of the time of a full fit); if the model is needed only at the end, as one refit is then cheaper than all the updates; and where a short burn-in is enough, as in most of these data sets.
- The comparison with the short fit was made afterwards from the runs below, so it is a description and no test. The stream study has no short fit.

### Cost (`cost.R`, `results/cost/`; 7 repeats, GitHub Actions, 4 cores)

Medians of the elapsed seconds. Every row is one job on one runner, so compare within rows only: the runners had different processors (AMD EPYC and Intel Xeon). No other job of the study ran on them at the time. The spread over the repeats was mostly below 10%.

| rows x predictors | full | short | update, 1% new | 5% | 20% | update / full | update / short | peak memory, MB: full, short, update (5%) |
|---|---|---|---|---|---|---|---|---|
| 1,000 x 10 | 0.07 | 0.05 | 0.05 | 0.05 | 0.05 | 0.69 | 1.02 | 97, 97, 103 |
| 5,000 x 10 | 0.31 | 0.20 | 0.20 | 0.20 | 0.20 | 0.64 | 1.00 | 113, 112, 123 |
| 20,000 x 10 | 0.77 | 0.48 | 0.48 | 0.49 | 0.48 | 0.64 | 1.03 | 162, 161, 180 |
| 100,000 x 10 | 7.43 | 4.62 | 4.54 | 4.54 | 4.49 | 0.61 | 0.98 | 472, 475, 486 |
| 1,000 x 200 | 0.10 | 0.07 | 0.08 | 0.08 | 0.08 | 0.76 | 1.10 | 108, 108, 121 |
| 5,000 x 200 | 0.33 | 0.22 | 0.23 | 0.23 | 0.23 | 0.71 | 1.06 | 164, 163, 177 |
| 20,000 x 200 | 0.97 | 0.67 | 0.68 | 0.69 | 0.70 | 0.71 | 1.03 | 303, 302, 397 |
| 100,000 x 200 | 10.63 | 6.64 | 6.39 | 6.38 | 6.28 | 0.60 | 0.96 | 1250, 1252, 1706 |
| 1,000 x 10, classes | 0.13 | 0.10 | 0.10 | 0.10 | 0.10 | 0.73 | 1.00 | 104, 103, 112 |
| 20,000 x 10, classes | 2.01 | 1.41 | 1.41 | 1.41 | 1.40 | 0.70 | 1.00 | 151, 152, 165 |

- **The number of new rows does not matter**, because every iteration goes over all the rows.
- **Where the time goes**: 70 to 89% of an update are the draws that are kept, 9 to 15% the burn-in (estimated from updates with a burn-in of 300) and 0.4 to 20% the work in R (the model matrix and the prior of sigma^2: most with 200 predictors).
  An update can therefore not be much faster unless it keeps fewer draws.
- **Memory**: an update needs more than a refit, as the old model with its rows is held beside the new one. Without that (peak less the memory before the fit) it is up to 33% more, and the same with 100,000 rows of 10 predictors.
- **The size of the model does not grow with the updates**: after 60 updates to 2,000 rows it has 1.73 MB in R (10 predictors) and 7.60 MB (200), a fit from scratch to the same rows 2.04 and 7.89 MB. The files are no larger either
  (`saveRDS` 1.44 against 1.58 MB; exported with the training data 1.59 against 1.72, without 1.47 against 1.61).
- **No memory leak**: 300 updates of the same 2,000 rows in one process level off at 168 MB after about 60, and 300 fits from scratch at 151 to 155 MB. The engine keeps the unpacked trees of one old model (6 MB); the rest was not traced. (The `rss` of
  `size.csv` grows for another reason too: that process also makes the fits from scratch and the files.)

The stream of 500 to 2,000 rows (seconds, with the first fit):

| predictors | batches of | updates | updated | refitted, defaults | refitted, burn-in 50 | one refit at the end |
|---|---|---|---|---|---|---|
| 10 | 500 | 3 | 0.29 | 0.40 | 0.28 | 0.14 |
| | 100 | 15 | 1.11 | 1.58 | 1.05 | 0.14 |
| | 25 | 60 | 4.17 | 6.15 | 3.97 | 0.14 |
| 200 | 500 | 3 | 0.32 | 0.41 | 0.30 | 0.15 |
| | 100 | 15 | 1.24 | 1.65 | 1.15 | 0.15 |
| | 25 | 60 | 4.69 | 6.27 | 4.32 | 0.15 |

## No drift: updating along a stationary stream (`stream.R`, `results/stream.csv`)

All rows are independent draws of one process that never changes. A first fit to 500 rows, then updates (burn-in 50) to 2,000 rows; at n = 1,000, 1,500 and 2,000 the updated model is compared with `bartMachine()` on the same rows. 30 replicates of
each process, set before the run. The figures are the error of the true f, online / refit, with 95% intervals over the replicates. Descriptive: the rule at the top of `study.R` is not applied here.

| at n = 2,000 | 3 updates (of 500 rows) | 15 (of 100) | 60 (of 25) | first model, never updated |
|---|---|---|---|---|
| Friedman #1 | 1.061 [1.045, 1.077] | 1.103 [1.082, 1.124] | 1.149 [1.133, 1.166] | 1.654 |
| linear | 1.020 [1.005, 1.036] | 1.086 [1.071, 1.101] | 1.095 [1.082, 1.109] | 1.542 |
| 3 of 200 predictors matter | 1.029 [1.013, 1.045] | 1.072 [1.053, 1.092] | 1.098 [1.077, 1.119] | 1.688 |
| steps | 0.889 [0.847, 0.934] | 0.826 [0.782, 0.873] | 0.793 [0.755, 0.833] | 1.716 |
| classes (error of the probability) | 1.000 [0.990, 1.010] | 0.997 [0.987, 1.008] | 0.995 [0.984, 1.007] | 1.549 |
| all five, geometric mean | 0.998 [0.986, 1.010] | 1.011 [0.998, 1.025] | 1.017 [1.007, 1.028] | |

- **The mean over the processes hides opposite effects**: on the smooth functions the updated model is 2 to 15% worse, on steps 11 to 21% better, on classes the same. In the error of a new y, most of which is noise, that is at most 1.9% (Friedman, 60 updates)
  and below 1% on the other processes.
- **The gap grows with the number of updates.** With 60 instead of 3 updates the ratio is 1.08 times as large on Friedman, 1.07 on the linear function and 1.07 with 200 predictors. It also grows along the stream on these three, by 2 to 5% from n = 1,000 to 2,000.
- **It is mostly the length of the chain, not the updating.** Against a fit from scratch with chains as long as all the updates together, the ratio over the five processes is 0.985 [0.973, 0.996], 1.002 [0.990, 1.014] and 1.002 [0.990, 1.014]. Such long fits lose
  6 to 18% on Friedman and gain 12 to 22% on steps by themselves. The exception is 200 predictors with 60 updates: 1.031 [1.012, 1.050], a small loss due to the updates themselves.
- **The intervals get too narrow in the same way.** After 60 updates the 95% intervals of f cover 0.914 on Friedman (refit 0.974) and 0.951 on the linear function (0.976); elsewhere 0.978 or more. Those of y cover 0.945 to 0.947 (refit 0.947 to 0.965).
- The new rows are worth far more than any of this: the first model, never updated, has an error 1.5 to 1.7 times the refit's.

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
