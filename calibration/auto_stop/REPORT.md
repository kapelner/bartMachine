# Two pooled rules for a build that ends by itself (2026-12-30)

**Rule 1, "is the burn-in over?": don't build it.** It never stopped too early at tolerance 0.001, but it fails the second condition: on Friedman #1 it passed in 0, 0 and 38% (SE 12%) of the runs with 4, 8 and 16 chains (step function: 0, 16 and 70%). And its answer means
little. The true drift between two windows is below the tolerance almost from the start in every data set, so what the rule waits for is not the end of the drift but a drift estimate with little noise.

**Rule 2, "are there enough draws?": don't build it as designed. A changed version is defensible.** Its number is right: the estimated gap equals the true sampling error within about 5%. Where it stopped, that error was above twice the tolerance in at most 4% of the runs of any function.
But it cannot see what is left of the burn-in, so by the distance from the posterior it stops too early in 10 to 49% of the runs, more often the more chains there are. And at 0.001 it costs 12 times the work of the default for 2% less error.
The change: report the gap for every model, as the *sampling error of the mean prediction for this burn-in*, and stop on it only as an option with that name, not as "converged".

**Simply running more chains is better than either rule.** With burn-in 250 and the same 1,000 draws in total, 8 chains have 4% and 16 chains 6% less error than the default in the simulations (3% and 5% on real data), for 1.5 and 2.5 times the work.

## Against the conditions fixed beforehand (tolerance 0.001)

| condition | rule 1 | rule 2 after a burn-in of 250 |
|---|---|---|
| a. at most 5% of stops with a true error above twice the tolerance | met: 0. But hardly possible to fail, see section 1 | sampling error alone: met (0.8%, 0.1%, 0% for C = 4, 8, 16). **Against the reference: failed** (10%, 23%, 49%) |
| b. passes in most runs on Friedman #1 and the step function | **failed**: 0, 0, 0.38 (0.12) and 0, 0.16 (0.10), 0.70 (0.23) | - |
| c. no loss in RMSE of f against 1,000 draws | - | met on average, 0.979 (0.004) for C = 4. **Not everywhere**: Friedman #1 1.012 (0.005), and real data `winered` 1.006 (0.002) |

## What was run

- **Simulations**: the chains saved by `../auto_burn_in/` (Friedman #1 with and without the sparse prior, step, linear, binary; 4 data sets each, 64 chains of 16,250 iterations, 16 reference chains of 200,000). The rules see 50 training rows. For the error on new rows the same fits were
  made again with the same seeds: all 320 gave identical chains, so the decisions are those of the saved chains and only the predictions for 250 new rows are new.
- **Real data**: boston, concrete, winered, cpu, ankara, and breast cancer and ionosphere for classification; 3 folds of the study's 10, 32 chains of 16,250 iterations and 8 reference chains of 100,000. Chosen before any result.
- **Units**: everything is a share of var(y). For classification it is the squared error of the predicted probability divided by the variance of the 0/1 response, which is the Brier score of the constant prediction.
- **Groups**: 64 random groups of C chains per data set. Standard errors count only disjoint groups and are never below the spread between data sets. A rate of 0 means below 0.05, 0.09 and 0.17 (95% limits, one simulated cell) for C = 4, 8 and 16.

## 0. The confidence limit of the drift

The jackknife of the plan does not hold its level on synthetic data (`check_synthetic.R`): with the drift exactly at the tolerance it passes up to 3%, 7% and 12% of the time for C = 4, 8, 16, where 0.7% is allowed. When the average difference is small by chance, its standard error is too small as well.
I replaced it before looking at any BART chain. A noncentral F limit was tried first and is not exact either. The limit used, `t_top`: the length of the average difference vector plus t times its standard error in the noisiest direction. Its worst case is 0.6%, 0.7% and 1.0% with normal differences, and 4 to 5% with
strongly skewed ones (exponential), where every limit fails. It is conservative: without any drift it passes only once the noise s^2 / C is well below a tenth of the tolerance for C = 4, and about a tenth for C = 8 and 16.

## 1. Rule 1

Share of runs that passed by 16,000 iterations (SE), tolerance 0.001, `doubled` windows, and the median checkpoint:

| cell | C = 4 | C = 8 | C = 16 | jackknife instead, C = 4 / 8 / 16 |
|---|---|---|---|---|
| friedman | 0 | 0 | 0.38 (0.12), 16,000 | 0.35 / 1 / 1 |
| dense (`sparse = FALSE`) | 0 | 0 | 0.05 (0.05), 16,000 | 0.23 / 1 / 1 |
| step | 0 | 0.16 (0.10), 8,000 | 0.70 (0.23), 4,000 | 0.61 / 0.98 / 1 |
| linear | 0 | 0.81 (0.15), 16,000 | 1.00, 4,000 | 0.95 / 1 / 1 |
| class | 0 | 0.11 (0.07), 16,000 | 1.00, 8,000 | 0.66 / 1 / 1 |

- The `thirds` windows are alike (friedman 0, 0, 0.47; step 0, 0.19, 0.75). At tolerance 0.002 nothing passes on friedman for C = 4 and 8 either; for C = 16 everything passes there, at 1,000. At 0.005 and C = 16 friedman, dense and step pass at 250, where the bias is largest.
- With the jackknife the rule passes more, but 23% (SE 23%) and 26% (25%) of its stops on step for C = 8 and 16 are too early, all in one of the four data sets.

**Does it test anything?** True values, in thousandths of var(y) (mean of the 4 data sets), so the tolerance is 1.0:

| cell | squared bias at 250 | 1,000 | 4,000 | 16,000 | true drift at 250 (`doubled`) | 1,000 |
|---|---|---|---|---|---|---|
| friedman | 1.24 (0.17) | 0.63 | 0.24 | 0.09 (0.08) | 0.28 (0.07) | 0.10 |
| dense | 1.89 (0.26) | 0.85 | 0.33 | 0.09 (0.12) | 0.63 (0.13) | 0.14 |
| step | 3.14 (0.55) | 1.69 | 0.94 | 0.14 (0.18) | 0.82 (0.15) | 0.15 |
| linear | 0.00 (0.04) | 0.02 | -0.01 | -0.01 (0.03) | 0.39 (0.13) | -0.01 |
| class | 0.10 (0.08) | 0.01 | 0.00 | -0.01 (0.05) | 0.53 (0.22) | 0.02 |

- The bias at iteration 250 is already below twice the tolerance in friedman, linear and class, and in 2 of the 4 data sets of dense. Condition a could only fail on step and, barely, on dense. So **at 0.001 the default burn-in is already good enough by the rule's own standard** in most cases.
- The drift is below the tolerance from 250 on in every simulated data set but two (1.06 and 1.08 at 250), and from 500 on in all. On real data it is above it only in boston, concrete (1.2 each) and ionosphere (1.1, and 1.6 at 500).
- **Drift is not bias.** Where bias remains, the drift between the windows is about 17% of it (median; 2 to 63%). One step data set still has a squared bias of 4.1 at 2,000 iterations, with a drift of at most 0.2.
- For the rule to do something on Friedman #1 the tolerance would have to be about 0.0002 to 0.0003. At 16,000 iterations and C = 16 the noise is 0.00023, and the rule needs about a tenth of the tolerance: more than 100 chains.

On **real data** it passed at 250 (ankara and cpu with 8 and 16 chains; cpu with 4 chains by 500), late (breast), or in none of the runs with 4 and 8 chains (boston, concrete, winered, ionosphere). On cpu it declares the burn-in over at 250, while a burn-in of 16,000 has 23% (SE 8%) less error on new rows: its bias on the training rows is a
hundred-thousandth of var(y). var(y) is a loose yardstick when there is little noise, and training rows do not stand for new ones.

## 2. Rule 2

After a burn-in of 250, tolerance 0.001. "Early" is the share of stops with a true error above 0.002: from sampling alone, and against the reference. Error on new rows is the ratio to 1,000 draws of the same chains.

| cell | C | mean number of draws | early, sampling | early, reference | RMSE of f, ratio | coverage of 95% intervals, 1,000 draws -> rule |
|---|---|---|---|---|---|---|
| friedman | 4 | 29,700 | 0 | 0.00 (0.01) | 1.012 (0.005) | 0.969 -> 0.985 |
| | 8 | 6,800 | 0 | 0.22 (0.09) | 0.997 (0.001) | 0.989 -> 0.995 |
| | 16 | 1,000 | 0 | 0.61 (0.21) | 1 | 0.996 |
| dense | 4 | 59,300 | 0 | 0.01 (0.01) | 0.990 (0.012) | 0.961 -> 0.987 |
| | 8 | 16,300 | 0 | 0.13 (0.06) | 0.990 (0.013) | 0.980 -> 0.994 |
| | 16 | 1,020 | 0 | 1.00 (0.02) | 1.000 | 0.992 |
| step | 4 | 12,700 | 0.04 (0.02) | 0.46 (0.16) | 0.938 (0.014) | 0.979 -> 0.990 |
| | 8 | 2,100 | 0.00 (0.01) | 0.80 (0.12) | 0.984 (0.009) | 0.981 -> 0.986 |
| | 16 | 1,000 | 0 | 0.86 (0.12) | 1 | 0.986 |
| linear | 4 | 3,800 | 0 | 0 | 0.982 (0.003) | 0.996 -> 0.998 |
| class | 4 | 8,700 | 0 | 0 | 0.973 (0.003) | 0.958 -> 0.966 |

Linear and class with 8 and 16 chains: never early, ratios 0.984 to 0.995 (`results/sim/rule2_summary.csv`).

- **The estimate is right.** Mean estimated gap / mean true sampling error is 0.94 to 1.04 in all simulated cells up to 16,000 draws (0.91 to 1.15 beyond, where little of the pool is independent), and 0.92 to 1.08 in 90% of the real cases.
- **It does not see the bias.** More chains reach the gap sooner and then stop with the whole bias of iteration 250 left. That is no loss in prediction here, as the fits closer to the posterior are not better on Friedman #1, but the model may not be called converged.
- Real data, C = 4: sampling error early in 0.1% of the stops, against the reference 2.7% (C = 8: 20%, C = 16: 37%).
- **After rule 1** there is little left to do: with 16 chains 1,000 draws were enough on friedman, dense and step.
- Tolerance 0.005 practically always gives 1,000 draws (nothing happens); 0.0005 needs 2 to 4 times the draws of 0.001 with C = 4 (dense is cut off at 64,000) and loses 3.4% (0.3%) on friedman with C = 4. At 0.002 and C = 4 the rule used 3,650 draws on average (2.3 times the work) and was never worse than 1,000 draws in the simulations (friedman 0.986 (0.002), mean 0.984 (0.002));
  on real data the mean is 0.992 (0.005) and winered 1.004 (0.001). It was a secondary setting, so this is a lead and not a result.

## 3. What each way costs and gains

Error on new rows as a ratio to the default (4 chains, burn-in 250, 1,000 draws), mean over the 5 functions and the 7 data sets; work in iterations summed over the chains (default: 2,000). Where rule 1 does not pass it gives up at 16,000.

| | C | simulated: error | work | real: error | work |
|---|---|---|---|---|---|
| **default** | 4 | 1 | 2,000 | 1 | 2,000 |
| more chains, 1,000 draws | 8 | 0.963 (0.003) | 3,000 | 0.972 (0.010) | 3,000 |
| | 16 | 0.938 (0.005) | 5,000 | 0.951 (0.022) | 5,000 |
| rule 2 | 4 | 0.979 (0.004) | 23,800 | 0.984 (0.007) | 22,900 |
| | 8 | 0.952 (0.003) | 9,000 | 0.967 (0.011) | 14,600 |
| | 16 | 0.936 (0.005) | 5,900 | 0.953 (0.022) | 9,000 |
| rule 1, then 1,000 draws | 4 | 1.031 (0.006) | 65,000 | 1.007 (0.007) | 56,000 |
| | 8 | 1.001 (0.006) | 124,000 | 0.977 (0.011) | 81,500 |
| | 16 | 0.987 (0.006) | 180,500 | 0.955 (0.022) | 145,000 |

On one core Friedman #1 takes 0.45 s for the default, 0.7 and 1.1 s with 8 and 16 chains, 6.9 s with rule 2 and C = 4, and 15 to 57 s with rule 1. The price of more chains: the intervals of f cover too much (friedman 0.969, 0.989, 0.996).

## Flaws of the design

1. **Rule 1 measures the wrong thing.** Drift between consecutive windows is a small and variable part of the bias that is left; no tolerance on it bounds the bias.
2. **var(y) as the unit is loose where there is little noise** (cpu). On Friedman #1, 0.001 var(y) is 0.025 of the noise variance. The noise variance may be the better unit; that was not tried.
3. **The two answers do not add up.** Rule 2 stops sooner with more chains, when the bias, which it cannot see, is a larger part of the error.
4. **Rule 1's cap decides most runs**, and the cap (16,000) can be worse than not having asked: +16% error on Friedman #1.

## Limits

- 4 simulated data sets per function and 3 folds per real data set; one size each. The ratios on cpu (209 rows) and breast vary much between folds. Folds share training data, so the standard errors on real data are too small.
- The reference is itself noisy: 0.01 to 0.15 thousandths of var(y) in the simulations and up to 0.8 on real data (winered; its bias has a standard error of 0.7 to 1.5 at 250). This noise is subtracted, but the early rates of winered against the reference mean little.
- 50 training rows stand for all of them. Coverage on 60 new rows, simulated data only.
- The chains end at 16,250 iterations. With C = 4 rule 2 had not finished there (64,000 draws) in 30% of the dense, 3% of the step, 62% of the winered and 16% of the concrete runs; they count with 64,000 draws. After a stop of rule 1 at 16,000 only 250 iterations per chain are left, which cut
  rule 2 short on class (13% of the runs for C = 16, all of the few for C = 8) and linear (27% for C = 8). Longer chains were not run, as they would not change a verdict.
- The pool starts with `num_burn_in = 60`, as in the study before.

## How to rerun

    R_LIBS=<library> STUDY_DATASETS=<folder with the csv files> calibration/auto_stop/run_all.sh <raw dir> <units folder of auto_burn_in/study.R>
    scripts/dev/compute_slot.sh Rscript calibration/auto_stop/check_synthetic.R

About 1 h 45 min of fits and 40 minutes of analysis with 6 processes on a busy machine, 0.8 GB of raw results. boston and ankara are not in the repository (`datasets/download_data.R` fetches them). `results/run_info.txt` has the provenance of every step, the failed one included.

Files: `stop_rules.R` (the rules and limits), `check_synthetic.R`, `problems.R` (data), `chains.R` (fits), `analyze_chains.R` (rules on groups of chains, and the truth), `summarize.R` and `compare.R` (the tables), `results/sim`, `results/real`.
