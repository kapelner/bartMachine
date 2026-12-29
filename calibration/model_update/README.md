# Models updated in chunks against models fitted to all the data (2026-12-29)

**Question.** Is a model that takes in its data in chunks, with `bart_machine_update()`, as accurate as one fitted to all the data at once, and is it faster?

**Answer: on average as accurate, but it does not pass the rule that was set beforehand, so it is not settled that the function should be released.** The rule (top of `study.R`) wants the upper end of the 95% interval of the
mean error ratio, chunks / full fit, below 1.01. With the chunks in random order it is 1.017 at a burn-in of 25 and 1.020 at 50, though the means are 0.989 and the medians 1.000 and 1.001. The intervals are wide because
the data sets differ, mostly in favor of the updates (`parkinsons` 0.79, `automobile` 0.90). There is one clear failure, when the data drift (below).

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
  predictor hardly varies, so the trees do not split on it, and the split probabilities that the update takes over from them keep it out. With uniform probabilities in the first 10 iterations of an update the loss is gone, at no cost in
  time; that is a prototype and not adopted ([`drift/`](drift/README.md)).

## Time (`results/time.csv`)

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

The runs used the engine of commit 58a39ef3. The later fix (28c9c541) only refuses starting values that no chain could have drawn, so it does not change these results.
