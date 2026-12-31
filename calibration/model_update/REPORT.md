# Why `bart_machine_update()` was shelved (2026-12-30)

## Summary

`bart_machine_update()` takes new rows into a fitted bartMachine by restarting its chains from their last draws on all the data, with a short burn-in. It works as designed: it samples from the same posterior as a refit, and the one serious
fault found, a loss of accuracy when the data drift, was repaired. It was shelved because **it is not worth having**:

1. **It saves no time against the obvious alternative**, a fit from scratch with the same short burn-in: 0.96 to 1.10 of its time, with as much memory or more, and the same accuracy on nearly every data set.
2. **It failed the accuracy rule set beforehand**, twice: the upper end of the 95% interval of the mean error ratio to a full fit was 1.020 and then 1.018, where the rule wanted less than 1.01.
3. **Along a stream of updates it moves away from what a refit gives**: on smooth functions the errors grow and the intervals get too narrow.

Users with new data should fit the model again, with a shorter `num_burn_in` if time matters.

## What was tried

Each chain starts from the trees and sigma^2 (and k, if it is sampled) of its own last kept draw. All rows, old and new, are sent down these trees; the scale of `y`, the prior of sigma^2 and the model matrix are made anew from all rows. After a
burn-in of 50 iterations the chain draws a complete new set of samples. The hope was that good starting trees would replace the default burn-in of 250.

## Reason 1: there was little burn-in to save

With 4 chains and 1,000 draws, a regression takes this many iterations per chain, and each goes over all the rows:

| | burn-in | kept draws | iterations |
|---|---|---|---|
| `bartMachine()`, defaults | 250 | 250 | 500 |
| `bart_machine_update()` | 50 | 250 | 300 |
| `bartMachine(num_burn_in = 50)` | 50 | 250 | 300 |

An update can therefore at best take 0.6 of the time of a default fit, and it can never beat the short fit, which runs the same iterations. The measurements agree (1,000 to 100,000 rows, 10 and 200 predictors, 7 repeats):

| One update | against the default fit | against the short fit |
|---|---|---|
| Elapsed time | 0.60 to 0.76 | 0.96 to 1.10 |
| Peak memory of the process | 1.00 to 1.38 | the same |

The times are averages over updates with 1, 5 and 20% new rows; the single medians are 0.59 to 0.79 and 0.95 to 1.14.

- The number of new rows makes no difference to the time: 1% new rows cost as much as 20%.
- 70 to 89% of an update are the kept draws, which it does not shorten; its burn-in is 9 to 15%.
- With one chain the burn-in is a smaller part of the fit still, and an update takes 0.84 to 0.94 of the time of a default fit.
- The memory is higher because the old model, with its rows, is held beside the new one.
- Growing from 500 to 2,000 rows in 60 updates (10 predictors) took 4.2 s, refitting after every batch 6.2 s, short refits after every batch 4.0 s, and one refit at the end 0.14 s.

## Reason 2: the old trees hardly help

The update is only worth its complexity if starting from the old trees is better than starting from nothing. On most data it is not, because bartMachine predicts about as well after 50 iterations as after 250. Error on held-out records,
20 data sets, 20 replicates:

| | mean ratio [95% interval] | median |
|---|---|---|
| short fit / default fit | 1.007 [0.986, 1.029] | |
| update / short fit | 0.983 [0.939, 1.030] | 0.999 |
| update / short fit, without `parkinsons` | 1.005 [0.993, 1.017] | |

18 of the 20 ratios of the update to the short fit lie between 0.976 and 1.013. The exceptions are `parkinsons` (0.65), whose chains are far from converged after 250 iterations (R-hat of f 1.7), and `forestfires` (1.10), where the short fit is
better than the update and the default fit. A longer burn-in from scratch does for `parkinsons` what the updates do: against fits of equal length its ratio is 0.99.

The comparison of the update with the short fit was made after seeing the results, so it describes and does not test.

## Reason 3: the accuracy rule was not passed

The rule, set before the first run: over the data sets, the 95% interval of the mean error ratio (chunks / default fit) lies below 1.01, no data set is clearly worse, and coverage stays within 0.01.

| Random order, burn-in 50 | mean ratio [95% interval] | median | clearly worse | change in coverage of y |
|---|---|---|---|---|
| First run | 0.989 [0.959, 1.020] | 1.001 | none | -0.001 |
| Repeat, after the repair | 0.990 [0.963, **1.018**] | 1.001 | none | -0.002 |

**This failure is the weakest of the reasons.** The interval is wide because `parkinsons` (0.77) differs so much from the others: a data set on which updating did well made the rule fail. With this spread between 20 data sets the interval reaches
about 0.028 above the mean, so only a mean below about 0.98 could have passed. The rule asked for a clear gain, not for "no worse than 1%". Without `parkinsons` the ratio is 1.004 [1.001, 1.007], which would pass, but that was looked at
afterwards. The function would have been shelved for reasons 1 and 2 had the rule been passed.

## Reason 4: many updates act like one very long chain

Each update continues the old chains. After 20 chunks a chain has run 6,200 iterations, against 500 in a default fit. Long chains predict worse than the default short ones on smooth functions, which is a property of the posterior that earlier
studies here found (`../sigma_drift/`, `../stationary_prior/`), and better where 500 iterations are too few or the function has steps.

A stationary stream, all rows iid, from 500 to 2,000 rows; error of the true f, updated / refit at 2,000 rows, 30 replicates:

| | 3 updates | 15 | 60 |
|---|---|---|---|
| Friedman #1 | 1.06 | 1.10 | 1.15 |
| linear | 1.02 | 1.09 | 1.10 |
| 3 of 200 predictors matter | 1.03 | 1.07 | 1.10 |
| steps | 0.89 | 0.83 | 0.79 |
| classes | 1.00 | 1.00 | 1.00 |

- Against fits from scratch with chains of equal length, the average over the five is 0.985, 1.002 and 1.002: the length is the cause, not the updating. The exception is 200 predictors with 60 updates, where updating itself costs 3%.
- In the error of a new `y` the loss is at most 2%.
- The 95% intervals of f cover 0.914 on Friedman #1 after 60 updates, against 0.974 of a refit.

So the result of an update depends on how the data were cut into batches, which a refit does not. For a function meant for streams this is a fault of its own.

## What was not a reason

- **Drift.** With the sparse prior (the default), updates at first took over the old split probabilities. A predictor that hardly varied in the old rows had almost no probability of being tried, so chains missed it when it began to matter: the error
  of f was 1.43 times a full fit's with 3 useful of 200 predictors, and 2.59 if one had been constant. Starting each update from equal probabilities for 10 iterations brought that to 1.02 and 1.08 ([`drift/`](https://github.com/kapelner/bartMachine/blob/archive/model-update/calibration/model_update/drift/README.md)).
- **A bug.** A long update and a long refit agree in distribution, and fits from scratch are bit-identical to before.
- **A memory leak.** 300 updates of the same rows level off at 168 MB.

## What we should have seen earlier

- That an update and a short fit run the same number of iterations follows from the design. Putting the short fit beside the update in the first cost estimate would have shown that there was no time to gain.
- The first benchmark had the short fit as a control, at 1.005 of the default fit's error. It was reported, but the recommendation then was still to release the function as experimental. The cost study should have come before the repeat.
- The rule compared with the default fit only. It should have asked for a gain over the best simple alternative, and been checked for whether 20 data sets could pass it.

## What would make it worth another look

A cost that depends on the new rows and not on all of them, or far fewer new draws. None of these was tried:

- **Reweighting the old draws** by the likelihood of the new rows, and running chains only when the weights degenerate. Cheap for small batches; it breaks down when a batch is informative.
- **Keeping some of the old draws** and replacing a part per update. They are draws from the posterior without the new rows, so this is an approximation that needs a study of its own.
- **Data too large to go over again**, where sweeps on all rows are not possible and an approximate method competes with nothing. That is another algorithm than this one.

Slowly converging data alone are not enough of a reason: a longer burn-in does the same.

## Has somebody solved this? The literature (searched on 2026-12-30)

**We found no published streaming or online algorithm for BART's sum of trees**, that is, one that takes in new rows at a cost that does not grow with the old ones. A web search is not a systematic review, so one may exist. The closest work:

- **One tree, online: solved.** Dynamic trees (Taddy, Gramacy and Polson 2011, JASA; [arXiv 0912.1586](https://arxiv.org/abs/0912.1586); R package dynaTree) update a cloud of single trees by particle learning as rows arrive. Anagnostopoulos and Gramacy (2013,
  Entropy; [arXiv 1201.5568](https://arxiv.org/abs/1201.5568)) make memory and time per row constant: rows that leave a fixed-size pool are absorbed into the priors of the leaves, and old information can be discounted under drift. They warn that
  absorbed rows can no longer support a new split. It is one tree per particle, not a sum of trees.
- **Reweighting BART's draws: for removing rows.** Pratola, George and McCulloch ([arXiv 2203.14102](https://arxiv.org/abs/2203.14102)) reweight the draws to take out an influential observation without a refit. Weights on whole draws of the ensemble work
  badly, so they weight by terminal node. What we read covers removing rows, not adding them.
- **Particle methods for BART: batch.** Particle Gibbs for BART (Lakshminarayanan, Roy and Teh 2015; [arXiv 1502.04622](https://arxiv.org/abs/1502.04622)) uses sequential Monte Carlo to propose trees within an ordinary fit to fixed data.
- **BART used online: refitted.** BFTS, Thompson sampling with BART (Deng et al., ICML 2026; [arXiv 2602.07767](https://arxiv.org/abs/2602.07767)), calls a full chain at every round "computationally prohibitive" and refits from a cold start, at chosen
  rounds only.
- **Parts of the data combined: for large data, not streams.** LISA ([arXiv 1605.02113](https://arxiv.org/abs/1605.02113)) and sharded BART ([arXiv 2306.00361](https://arxiv.org/abs/2306.00361)).
- **Restarting from old trees, as we did.** This is possible in other software already. stochtree's `bart()` continues from a saved forest (`previous_model_json`), and dbarts has samplers whose data can be replaced
  (`setData()`). Their help pages do not say that the number of rows may change, but it may: in one try (Friedman #1, a fit to 500 rows continued on 1,000) dbarts 0.9.34 kept all its 134 leaves, and one iteration later the RMSE of f was 0.94 with
  dbarts and 0.89 with stochtree 0.4.5, which chains that start from stumps cannot reach at once. Each iteration goes over all the rows there too, so the reasons above should apply to them. We found no study of what this gains with new rows.

The obstacle fits what we saw. With one tree, the leaves have closed-form posteriors given the tree, so a row can be absorbed into them. In a sum of trees each tree is fitted to what the others leave over: when one changes, the residuals of all
rows change for the rest, so the old rows are needed again. This explanation is ours. The direct route to a real online BART would be to join the two ideas, a pool of recent rows with the older ones absorbed approximately; it is open research.

## Limits of the evidence

- Regression and binary classification, up to 100,000 rows and 200 predictors, with the default priors and 50 trees.
- The stream study had no short fit, so how a short refit does along a stream is not known.
- The first run's selection of a burn-in was cut from 25 to 12 replicates because the machine was busy.
- Why `concrete` is 5.6% worse than fits of equal length was not studied.

## Where everything is

This report is on the release branch too; everything else is only under the tag `archive/model-update`, not merged: the function (`R/R/bart_package_update.R`), the start of chains from given trees in the engine (`Chain::start_from`), `include_training_data` in `bart_machine_export()`, their tests, and the component
`sim-update` of the monthly calibration. The studies with all tables are in [`README.md`](https://github.com/kapelner/bartMachine/blob/archive/model-update/calibration/model_update/README.md) and [`drift/README.md`](https://github.com/kapelner/bartMachine/blob/archive/model-update/calibration/model_update/drift/README.md), the raw results in `results/` and `drift/results/`.
