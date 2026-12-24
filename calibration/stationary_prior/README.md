# Is there a default prior that does not overfit at stationarity? (2026-12-24)

**Question.** With its old default prior, BART predicted worse after a long burn-in than after today's 250 iterations (`../sigma_drift/`: 50 trees, before `sparse = TRUE`, Friedman #1 only). Does today's
default still do that, and is there another default whose long chains predict no worse than today's default does at burn-in 250?

**Answer: no candidate passes the rule for regression, so the recommendation is to keep the default prior and the burn-in of 250.** Classification needs no change: today's default already predicts no worse with
long chains there.

- **200 trees with alpha = 0.3** came closest. In well-specified simulated regression its RMSE of f is 0.921 (SE 0.005) of today's default at burn-in 250 and 0.930 (0.005) with long chains. It fails on real regression at
  burn-in 250: ratio 0.993 (0.015), upper limit 1.023 against the allowed 1.02. It also costs 1.7 to 3 times the time, twice the memory, and coverage of effects: in the causal model the 95% intervals of the individual effects
  cover 0.80 to 0.84 instead of 0.93 to 0.95.
- **k = 3** fails twice: real regression at burn-in 250 (0.985, SE 0.018, upper limit 1.022) and the coverage of its long chains in simulated regression (0.9399 on average, 0.94 required).
- **On real data long chains do not hurt today's default**: the test RMSE is 0.928 (SE 0.027) of that at burn-in 250. The loss is confined to simulated regression with smooth functions, mostly at n = 1,000.

"Long" is a burn-in of 20,000 with the same number of draws, chains and thinning as the default. Ratios below 1 are better than **today's default at burn-in 250 on the same data**. SEs in parentheses.

## 1. Does today's default still predict worse with long chains?

In simulated regression yes, on real data no, in classification no (`results/confirm_cells.csv`, `results/confirm_families.csv`).

RMSE of f, long chains / burn-in 250, today's default, 10 data sets per cell:

| function | n = 250 | n = 1,000 |
|---|---|---|
| Friedman #1 | 1.038 (0.025) | 1.172 (0.016) |
| Friedman #1, correlated predictors | 1.044 (0.017) | 1.185 (0.021) |
| Friedman #1, 300 predictors | 0.886 (0.029) | 1.169 (0.014) |
| linear | 1.007 (0.019) | 1.016 (0.012) |
| sparse (product and cosine) | 1.012 (0.015) | 1.127 (0.019) |
| step function | 0.967 (0.029) | 0.820 (0.035) |
| mean of these six | 0.991 (0.010) | 1.073 (0.010) |
| heteroskedastic (misspecified) | 1.096 (0.026) | 1.186 (0.022) |
| heavy-tailed (misspecified) | 1.071 (0.026) | 1.139 (0.013) |

| family | cells or sources | long chains / burn-in 250 |
|---|---|---|
| simulated regression, well-specified, RMSE of f | 12 | 1.031 (0.007) |
| the same, coverage of 95% prediction intervals | 12 | 0.958 -> 0.937, lowest cell 0.916 |
| real regression, test RMSE | 48 | 0.928 (0.027), median 0.995; better by more than 5% on 13, worse by more than 5% on 4 |
| the same, coverage of 95% prediction intervals | 48 | 0.952 -> 0.938 |
| simulated classification, balanced, Brier score | 16 | 0.996 (0.001) |
| simulated classification, 7% positives, Brier score | 16 | 1.000 (0.001) |
| real classification, Brier score as a share of the constant prediction's | 61 | difference -0.025 (0.014) |

- We do not pool simulated and real data into one number: they disagree, and the pooled value would only reflect how many of each we ran.
- The mean gain on real regression comes from a minority of data sets with little noise, which 250 iterations underfit (for example `auction_verification` 0.43, `fps_benchmark` 0.51, `r_cpu` 0.57). The typical
  data set hardly changes. The worst is `brazilian_houses`, 1.25.
- Coverage of prediction intervals falls with long chains in simulations and on real data alike.

## 2. How much is averaging error?

A chain that keeps 250 consecutive draws averages over a small part of the posterior. The third fit keeps as many draws of the same long chains, but every 40th sweep (`averaging.R`, first 3 data sets of each screening cell,
`results/averaging_error_pooled.csv`). RMSE of today's default against burn-in 250 on those data sets:

| | long, consecutive draws | long, spread-out draws | averaging error (their ratio) |
|---|---|---|---|
| regression, n = 200 | 0.989 (0.018) | 0.950 (0.011) | 1.041 (0.012) |
| regression, n = 1,000 | 1.051 (0.013) | 0.987 (0.014) | 1.065 (0.008) |
| classification, n = 200 | 0.983 (0.007) | 0.976 (0.005) | 1.008 (0.006) |
| classification, n = 1,000 | 1.003 (0.002) | 0.980 (0.010) | 1.023 (0.012) |

In regression at n = 1,000 consecutive draws make the error 6.5% (0.8%) larger, which is as much as the whole pooled loss of the long chains on these data sets. It does not explain everything: with spread-out draws Friedman #1 still loses 7.3% (3.3) instead of 10.9%, and the sparse
function 4.7% (2.5) instead of 14.5%, on 3 data sets each. The fit at burn-in 250 has averaging error of its own, which we did not measure, so this does not show that the posterior predicts better than today's default.

## 3. The two regression candidates

At **burn-in 250**, what users run, and with long chains:

| | 200 trees, alpha = 0.3: 250 | long | k = 3: 250 | long |
|---|---|---|---|---|
| simulated regression, RMSE of f | 0.921 (0.005) | 0.930 (0.005) | 0.958 (0.005) | 0.974 (0.005) |
| its worst cell | 1.023, step, n = 250 | 1.062, correlated, n = 1,000 | 1.019, correlated, n = 1,000 | 1.134, correlated, n = 1,000 |
| misspecified simulations, RMSE of f | 0.958 (0.008) | 1.013 (0.009) | 0.966 (0.007) | 1.058 (0.009) |
| real regression, test RMSE | 0.993 (0.015) | 0.944 (0.032) | 0.985 (0.018) | 0.926 (0.028) |
| its upper 95% limit (1.02 allowed) | **1.023** | 1.009 | **1.022** | 0.983 |
| its median data set | 1.000 | 0.996 | 0.998 | 0.990 |
| its worst data set | 1.34, `forest_fires` | 1.59, `forest_fires` | 1.18, `forest_fires` | 1.38, `forest_fires` |
| coverage of prediction intervals, simulated (lowest cell) | 0.952 (0.943) | 0.945 (0.935) | 0.956 (0.944) | **0.9399** (0.930) |
| coverage of prediction intervals, real | 0.950 | 0.938 | 0.953 | 0.939 |
| coverage of 95% credible intervals of f, simulated | 0.966 | 0.955 | 0.975 | 0.952 |

**Bold**: fails the rule. Today's default at burn-in 250 covers 0.958, 0.952 and 0.977 in the last three rows.

- On real data neither candidate gains at burn-in 250: the medians are 1.000 and 0.998. 200 trees with alpha = 0.3 is worse by more than 5% on 9 of the 48 sources and better by more than 5% on 6. After
  `forest_fires`, its worst are `brazilian_houses` (1.19, SE 0.37) and the versions of `r_boston` with missing values (1.09 to 1.11).
- With long chains both candidates gain on real data about as much as today's default does (0.944, 0.926 and 0.928), so that gain belongs to the long chains, not to the prior.

**Cost** (`costs.R`, `results/costs.csv`: 4 chains on the slot's threads, 5 repetitions; medians). The machine was shared, and the times of one fit varied up to fivefold, so the ratios of the confirmation,
one thread per fit, are the better measure of time.

| | 200 trees, alpha = 0.3 | k = 3 |
|---|---|---|
| time of a default fit, simulated / real regression, one thread | 2.37 (0.04) / 3.02 (0.08) times | 1.04 (0.02) / 1.02 (0.02) times |
| time, real classification, one thread | 1.84 (0.03) times | not a candidate |
| extra peak memory of a regression fit, n = 1,000 / 10,000 (today's default: 8 / 34 MB) | 23 / 67 MB | 11 / 35 MB |
| size of the fitted object, n = 1,000 / 10,000 (today's default: 1.6 / 3.7 MB) | 3.4 / 5.4 MB | 1.7 / 3.8 MB |

A burn-in of 20,000 takes about 30 to 37 times as long as today's default fit.

**Classification.** Both candidates, 100 cuts and 200 trees with alpha = 0.3, pass the rule, but today's default with long chains meets the same limits, so there is nothing to repair. At burn-in 250 neither gains:
real data +0.002 (0.003) and +0.005 (0.003) of the constant prediction's Brier score.

**Models built on the fits** (`study_driver.R`, `results/components.csv`, 5 replicates only; k = 3 not run). At burn-in 250, 200 trees with alpha = 0.3 lower the error for competing risks (0.79 to 0.82), recurrent events (0.75 to 0.81), the hurdle
model (0.86) and survival (0.91 to 0.92). In the causal model they do not (RMSE of the individual effects 0.99 to 1.16), and the coverage of those effects falls by 0.11 to 0.14 (SE 0.01 to 0.03). With today's default, long chains raise no error clearly in any of the five; coverage of the survival curve falls by 0.010 (0.003), to 0.972.

## 4. What follows

- **Keep the default prior and the burn-in of 250.** The rule asks for no loss in every family, and no regression candidate shows that.
- **What a change would need first.** (a) A new confirmation of 200 trees with alpha = 0.3 on data not used here, with more real data sources, since the spread between sources limits the precision. (b) The model components listed under "Not run".
  (c) An answer to the lost coverage of individual causal effects. (d) A decision that the gain, seen in simulations only, is worth two to three times the run time.
- **For users.** On data with little noise a longer burn-in can predict much better; on smooth functions with moderate noise it can predict worse. Held-out error decides, not the R-hat of sigma^2.

## Not run

**Heavy model components**: AFT (`sim-aft`), heteroskedastic forest (`sim-heteroskedastic-forest`), Bayesian causal forests (`sim-bcf`), forest fires with a variance forest (`bench-forestfires-hetero`), multiclass (`sim-multiclass`),
ordinal (`sim-ordinal`), random intercepts (`sim-grouped`) and linear part (`sim-linear-part`). None was run with today's default or with any candidate. (A smoke test ran one replicate of each with nu = 10, which gives no evidence.)
One replicate with long chains would take about 30 hours for today's default and the 200-tree candidate, and the study had 12. They could not have changed the verdict, but **a change of default would need them first**.

`sbc` was not run either: it draws f from a fixed prior of 200 trees with today's other settings, so it would test a candidate against another prior than its own. Nor were 50 trees with alpha = 0.3, or k = 3 combined with 200 trees.

## Doubts

- Real regression has 3 folds per data set, and single data sets are noisy: `r_cpu` with k = 3 is 0.43 on folds 1 to 3 and 1.32 on folds 4 to 10.
- The screening chose the candidates on Friedman #1, linear, step and sparse functions, which are also in the confirmation's simulated family (with other seeds). The real data are the independent test, and there the gain is absent.
- 20,000 sweeps are long enough for every arm that was kept, by the trajectories of 60,000 (`results/trajectories.csv`), except on the step function at n = 1,000, where the error still fell slowly. This was checked at n = 200 and 1,000 on two functions, not on the real data.

---

The rest is the design and the rules, in the order in which they were written.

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

## Candidates and size of the confirmation (2026-12-24, 03:00, after the screening and before any confirmation fit)

- **First look** (data sets 1 to 5, `results/first_look.csv`). Dropped in regression: 200 trees, nu = 10 with 200 trees, and every arm with 10 cuts. Dropped in classification: 200 trees and both arms with 10 cuts.
- **After 10 data sets** (`results/screen_choice.csv`): the larger of the two ratios is 0.927 for 200 trees with alpha = 0.3, 0.963 for k = 3, 0.987 for nu = 10 and 1.042 for 100 cuts in regression;
  1.007 for 100 cuts and 1.014 for 200 trees with alpha = 0.3 in classification.
- **Candidates.** Regression: 200 trees with alpha = 0.3, and k = 3. Classification, judged separately as the rule says: 100 cuts, and 200 trees with alpha = 0.3. A fixed k = 3 is a candidate for regression only,
  because classification samples k. Today's default with a long burn-in is run everywhere too.
- **Size.** 10 replicates of each simulated cell, 3 of the 10 folds of each real data set, long burn-in 20,000. The handover gave no numbers of replicates and folds, so these were set here from the
  screening's run times: 5 to 8 hours of the slot, with 9 left of the 12. The components of `study_driver.R` come last, in the time that is left.

## Added after the confirmation (2026-12-24, 10:30)

**Extra folds, not planned.** They were added after seeing that 200 trees with alpha = 0.3 misses the rule on real regression at burn-in 250 only by its upper limit (1.023 against 1.02). They show how much of
that limit is noise of the folds. The verdict of the rule stays that of the planned 3 folds, the extra folds get no verdict, and no further ones are run. All regression arms alike (today's default, 200 trees with
alpha = 0.3, k = 3), on the study's folds 1 to 10, which were fixed by its seed before, at burn-in 250 only. Written before any extra fold was looked at.

| test RMSE / today's default, burn-in 250 | planned folds 1 to 3 | all 10 folds | added folds 4 to 10 |
|---|---|---|---|
| 200 trees, alpha = 0.3 | 0.993 (0.015) | 0.987 (0.011) | 0.985 (0.011) |
| k = 3 | 0.985 (0.018) | 1.002 (0.003) | 1.009 (0.006) |

The upper 95% limits with all 10 folds are 1.009 and 1.008. The medians over the sources are 1.000 and 0.999 (`extra_folds.R`, `results/extra_folds.csv`). These numbers were computed because of the near miss, so they are no test, and the verdict above does not rest on them.

## How it was run

- Engine: 2.3.0 at commit d6dc05c, in a private library. Computing: 2.8 hours of the slot for the screening, 5.1 for the confirmation and about 1 for costs, extra folds and components, after about 2 for the trajectories.
- Six screening units were computed while the machine reported swap write errors. They were rerun: all 1,404 values except the times are identical.
- Units were split by arm after the first two data sets, to fit the turns with the slot. The fits are seeded per data set, so this changes no result, as the same rerun shows.

## Files

- `common.R`: arms, data and metrics. `trajectory.R`, `screen.R`, `confirm.R`: steps 1 to 3. `study_driver.R`: a component of `../run_study.R` with a candidate prior. `costs.R`: time and memory. `fetch_data.R`: OpenML-CTR23 and PMLB. `run_chunks.sh`: runs a script in turns of the compute slot.
- `analyze_screen.R`, `first_look.R`, `averaging.R`, `analyze_confirm.R`, `extra_folds.R`, `analyze_driver.R`: the tables.
- `results/`: `trajectories.csv`, `screen.csv`, `first_look.csv` (5 data sets), `screen_choice.csv` (10), `averaging_error.csv`, `averaging_error_pooled.csv`, `confirm_cells.csv`, `confirm_families.csv`, `extra_folds.csv`, `components.csv`, `costs.csv`.
