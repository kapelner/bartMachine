# Is there a default prior that does not overfit at stationarity? (2026-12-23)

STATUS: DRAFT. Design and decision rule, written before the confirmation. Results to come.

## Design

- **Today's default**: 50 trees, k = 2, (nu, q) = (3, 0.9), the nodes' distinct values as split values, `sparse = TRUE`; for binary classification also a
  sampled k and 1,500 draws. `../sigma_drift/` predates `sparse = TRUE`, so the baseline is measured again here.
- **Arms** (`common.R`): 200 trees; nu = 10, q = 0.75; `num_cuts` 100 and 10; k = 3; nu = 10 with 10 cuts; 200 trees with nu = 10, with 10 cuts, and with alpha = 0.3
  (`../depth_prior/`: alpha = 0.3 gave a sigma^2 closer to the truth at 200 trees).
- Every fit: 4 chains, the default number of draws after a burn-in of 250 (what users run) or 20,000 (the long chain), without thinning, so that only the burn-in differs. Every arm sees the same data.
- **1. Trajectories** (`trajectory.R`): 4 chains of 60,000 sweeps, Friedman #1 and step function, n = 200 and 1,000, 3 data sets: is 20,000 long enough for every arm?
- **2. Screening** (`screen.R`): Friedman #1, linear, step and sparse functions of the calibration study, n = 200 and 1,000, up to 10 data sets each (planned: 15); the Friedman and step
  functions for classification too. A third fit keeps as many draws of the long chains, but every 40th sweep: it measures the averaging error of 250 consecutive draws per chain (first 3 data sets of each cell).
- **3. Confirmation** (`confirm.R`, `study_driver.R`): the candidates below on the components of the calibration study, with other seeds.

- **Not run**: `sbc`. It draws f from a fixed prior of 200 trees with today's other settings, so it would test a candidate against another prior than its own.

## Screening rule (written before looking at any screening result other than run times)

The first 6 of the 180 planned screening fits took 0.4 hours of the compute slot, which projects to about 9 hours for the screening and 13 for a confirmation with two candidates, against a
cap of 12 for both. (The trajectories at n = 1,000 had been seen by then: Friedman #1 and the step function, 3 data sets each.) So:

1. **First look after 5 data sets per cell, all arms.** For each arm, the mean log ratio of its RMSE (of f, or of P(y = 1 | x)) to today's default at burn-in 250, over all functions and both n, with its SE
   over data sets. An arm is dropped if its long chain **or** its default-length chain is worse by more than 5% and by more than 2 SEs. Regression and classification are judged separately.
   Today's default is never dropped. If no other arm is left, the two with the smallest ratio of the long chain go on, so that the confirmation can test the negative result.
2. **Data sets 6 to 10** for the remaining arms only.
3. **At most two candidates** go to the confirmation: those with the smallest larger-of-the-two ratio (long chain, default length). Of two arms within one SE of each other, the cheaper one goes first.

**Cut** against the plan: data sets 11 to 15 of every cell for all arms, data sets 6 to 10 for the dropped arms, and the averaging-error fit after data set 3. Chain lengths are not cut.

## Decision rule (written before the confirmation)

All comparisons are with **today's default at burn-in 250** on the same data, as the mean log ratio over the cells of a family. Families: well-specified simulated regression
(RMSE of f), real regression (test RMSE), simulated classification, balanced and with 7% positives, and real classification (Brier score and log loss). SEs: over replicates
for simulations, between data sources for real data. A candidate is worth recommending if, in **every** family,

1. its long chain is not worse: the upper 95% limit of the ratio is at most 1.02, and in well-specified simulated regression the 95% prediction intervals cover 0.94 to 0.97
   on average and at least 0.93 in every cell;
2. the same holds at burn-in 250, the length users run.

The margin of 2% is a judgement, not a measurement: a smaller loss would hardly matter to a user, and smaller margins need more data sets than we can run. Misspecified simulations, the two simulated high-dimensional files, coverage of f,
time and memory are reported and weighed, but do not enter the rule. If no candidate passes, the recommendation is no change.

**Real classification.** Some data sets are predicted almost perfectly, and a ratio of two Brier scores near 0 says nothing. For every real data set and every arm alike, the
comparison is therefore the paired difference in score divided by the score of the constant prediction (the training share of ones). The limit is an upper 95% limit of 0.01, that is 1% of the
constant prediction's score. Simulated classification keeps ratios: its scores are far from 0.

nu and q belong to sigma^2, which a probit model does not have. In classification an arm that changes them is the same model as the arm without them.

**Seen before the rule on real classification was written:** the smoke test of `confirm.R` ran one fold of the real data with 200 trees and nu = 10 and with nu = 10, at burn-ins of 250 and 300,
and printed the comparison with the default. The candidates are chosen from the simulated screening only.

Candidates for the confirmation: *to be filled in from the screening, before the confirmation starts.*
