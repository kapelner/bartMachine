# Should a warm start be the default? (2026-12-30)

**Verdict by the rule fixed beforehand: no. `num_warm_start` stays 0.** The study stopped before its judging half, because no value of w met the conditions on the data that were to choose it.

- **15, 30 and 60 warm iterations failed the screen** (26 real and 4 simulated data sets). The mean error did not fall by even 1 SE on real data, and they cost 1.6, 2.1 and 3.0 times the time. A burn-in of 100 after a warm start failed too.
- **5 warm iterations passed the screen narrowly and failed on the choosing half** (39 real, 6 simulated): real error ratio 0.982 (SE 0.012), 1.5 SE where 2 are needed; simulated 1.025 (0.023), worse by 1.1 SE; `friedman200` loses beyond its noise; 1.26 times the time.
- **With 4 chains there is nothing to gain**: 0.997 (0.005) real, 1.016 (0.017) simulated for w = 5.
- **The time is better spent on more draws where the signal is smooth**: 60 warm iterations against the default given the same time: 1.058 (0.021) on real regression, 1.098 (0.047) simulated.
- **Intervals get worse**: a warm start makes the prediction intervals narrower, and their coverage on real data falls from 0.920 to 0.902 (w = 60).

It remains an option for data that need it. This "no" means "not shown", not "shown to be useless": see the limits.

## The rule

Error is the RMSE of y (real regression), of f or P(y = 1) (simulated), or the root of the Brier score (real classification). Ratios are geometric means over data sets, with the SE over data sets in parentheses, clustered by family (data sets that share records or a generator).

| condition, 1 chain | w = 5, choosing half | w = 15, screen | w = 30, screen | w = 60, screen |
|---|---|---|---|---|
| a. real: below 1 by 2 SE | 0.982 (0.012) **no** | 0.998 (0.023) **no** | 0.971 (0.034) **no** | 0.978 (0.040) **no** |
| a. simulated: not above 1 by more than 1 SE | 1.025 (0.023) **no** | 1.020 (0.019) **no** | 1.036 (0.039) yes | 1.012 (0.034) yes |
| a. no loss above 2% beyond the noise | **no**: `friedman200` 1.08 | yes | **no**: `friedman5000` 1.09 | yes |
| b. coverage of y, real, 0.93 to 0.97 and not worse than today (choosing half 0.926, screen 0.920) | 0.923 **no** | 0.908 **no** | 0.906 **no** | 0.902 **no** |
| b. interval score of f not worse, simulated | 1.051 (0.020) **no** | 1.067 (0.039) **no** | 1.144 (0.071) **no** | 1.113 (0.075) **no** |
| c. at most 1.25 times the time (real) | 1.26 (0.07) **no** | 1.58 (0.16) **no** | 2.08 (0.29) **no** | 3.02 (0.55) **no** |
| c. or better than the default in the same time: real | 0.986 (0.014), 1 SE | 1.015 (0.015) **no** | 0.992 (0.027), 0.3 SE | 0.999 (0.035), 0 SE |
| c. the same, simulated | 1.051 (0.017) **no** | 1.089 (0.035) **no** | 1.103 (0.051) **no** | 1.098 (0.047) **no** |
| d. the kinds | not run | not run | not run | not run |

The coverage fails its lower limit for today's default as well; the point here is that a warm start moves it further away. Losses were not checked again on new splits, as nothing was left to recommend.

## 1. The screen: all arms

26 real data sets (12 regression, 14 classification) and 4 simulated, 6 splits or replicates.

| arm | real | real regression | real classification | simulated | time, real |
|---|---|---|---|---|---|
| w = 5 | 0.965 (0.023) | 0.959 (0.039) | 0.970 (0.028) | 1.024 (0.041) | 1.21 |
| 15 | 0.998 (0.023) | 1.012 (0.015) | 0.987 (0.039) | 1.020 (0.019) | 1.58 |
| 30 | 0.971 (0.034) | 1.021 (0.015) | 0.931 (0.052) | 1.036 (0.039) | 2.08 |
| 60 | 0.978 (0.040) | 1.051 (0.039) | 0.920 (0.053) | 1.012 (0.034) | 3.02 |
| 15, burn-in 100 | 0.979 (0.025) | 0.985 (0.043) | 0.975 (0.030) | 1.011 (0.033) | 1.49 |
| 60, burn-in 100 | 1.005 (0.019) | 1.032 (0.032) | 0.983 (0.019) | 1.022 (0.038) | 2.95 |
| more draws, time of 5 | 0.983 (0.018) | 0.990 (0.007) | 0.977 (0.032) | 0.975 (0.022) | 1.17 |
| more draws, time of 15 | 0.984 (0.024) | 1.014 (0.025) | 0.958 (0.035) | 0.937 (0.029) | 1.52 |
| more draws, time of 30 | 0.979 (0.012) | 0.974 (0.012) | 0.984 (0.020) | 0.939 (0.021) | 1.99 |
| more draws, time of 60 | 0.979 (0.013) | 0.993 (0.022) | 0.968 (0.015) | 0.922 (0.031) | 2.84 |

- **The typical data set does not change**: the median ratio is between 0.999 and 1.002 for every w.
- **Why 5 went on**: its 0.965 was 1.5 SE below 1, and the plan asked for 1 SE and a time below 1.5. The mean hangs on two data sets: `ctr23_361267` (0.62; with 60 warm iterations the same data give 1.56, so this is noise) and `monk1` (0.71). On the choosing half its 10% trimmed mean is 0.997 and its median 1.000.
- **Time** depends on n and the predictors: 60 warm iterations took 11 to 17 times the default on data with thousands of records in the pilot, and up to 30 times in the screen.
- **4 chains**: w = 5, 15, 30, 60 against 0 give 1.006 (0.006), 1.014 (0.010), 1.006 (0.014), 1.009 (0.025) on real data, at 1.6 to 6.4 times the time.

## 2. Why less bias does not mean better predictions

`../two_starts/` found the early bias halved on Friedman #1 and nearly gone on `auction_verification`. What the numbers here show:

- The chain does get further: the posterior mean of sigma^2 is 8% (w = 5) to 15% (w = 60) lower on real regression data. The number of leaves hardly changes (0% to 1%).
- That gives narrower intervals (95% to 91% of today's width) that cover less, and no lower error. It fits the earlier finding that a much longer burn-in brings Friedman #1 closer to the posterior and predicts worse. The mechanism (one chain then averages over fewer different trees) is a guess; nothing here tests it.

**Do low-noise data gain?** Partly, for classification only (`noise.R`, written after the results were seen):

- **Regression: no sign of it.** With sigma^2 below 5% of var(y) (5 data sets), 60 warm iterations give 1.007. The rank correlation of the ratio with the noise is -0.12 (p = 0.72). `auction_verification`, the case that prompted this study, is in the judging half and was not fitted, so its gain in bias is neither confirmed nor refuted as a gain in error.
- **Classification with almost no error: yes, on average.** On `irish`, the three `monk` problems and `tic_tac_toe` (Brier score below 15% of a constant's) 60 warm iterations give 0.80, the same time in draws 0.92; the other 9 data sets 0.996. The rank correlation with the Brier share is 0.75 (p < 0.01). Three of the five are one family, their errors are tiny, and `monk2` alone gives 0.47.

**An automatic choice** is not supported by this. For regression, the OLS estimate of sigma^2 / var(y) does not predict the gain (rank correlation 0.31, p = 0.32). For classification, the quantity that does is known only after a fit. A lead would have to start from logical, noise-free classification problems, with new data.

## 3. What was known, and what is new

Known from 2.2.0 (`../mixing/`, `../new_options/`): 5 warm iterations gave 1.00 to 1.01 on average, up to 30% worse, at twice the time with 200 trees; they help where the burn-in is far too short (`pole`, 1,000 predictors). This study agrees about 5. New: 15 to 60 iterations, `sparse = TRUE` and one chain as today's defaults, a shorter burn-in after a warm start, the comparison at equal time, and more real data sets.

**The warm start and `sparse = TRUE`**: a warm iteration weights the predictors by the current split probabilities, which are updated only after half of the burn-in. With burn-in 250 all of up to 125 warm iterations therefore see equal probabilities. With burn-in 100 and w = 60 the last 10 warm iterations see learned ones.

## 4. What a change of the default would break

- **It would have to mean 0** where the engine or R refuses it: `heteroskedastic = TRUE`, `quantile`, `nonparametric_errors`, `soft_splits`, multiclass `"logit"` (each tried here), and count models and weights (from the code). It would also have to be at most `num_burn_in`, as `num_burn_in = 3` with w = 5 is an error. It works with binary responses, `probit` and `probit_independent`, missing data, censoring, random intercepts and `linear_covariates`.
- **Every seeded result without a given `num_warm_start`**: all 227 calls of `bartMachine()`, `build_bart_machine()` and `bartMachineCV()` in the text of the R tests lack it, or pass it through `...`; likewise 3 of 3 in the fixtures and 8 of 8 in `bindings/reference/*.R`. `fingerprint_fits.R` and the vignette never name it, so the fingerprints and all vignette outputs change, and with them the reference files.
- **The C interface and the 13 languages** have the option with default 0; code, documentation, references and vignettes of all would follow.

## Limits and flaws of the design

- **Low power.** With 26 data sets the SE is 0.02 to 0.04. For w = 60 the real mean of 0.978 is compatible with a gain of 8% as well as with a loss of 6%. What rules it out as a default is its cost, the coverage, and that more draws do at least as well in regression.
- **The threshold to go on (1 SE) was loose.** Among six arms, one passing by chance is not surprising, and it did.
- **The choosing half contains the screen**, so its result for w = 5 is favoured by selection. It failed anyway.
- **Equal time was measured in each unit** by CPU time on a shared machine, so those arms cannot be repeated exactly. Their extra time went into draws, which also makes a larger model; the default took slightly less time than the warm start it is compared with (3% to 7%).
- 6 of the 12 simulated functions are Friedman #1 in some form; only 4 and 6 were used here.
- **Not done**: the judging half (38 real, 6 simulated data sets; untouched), the kinds of condition d, new splits for the losses, the spread over seeds on fixed data, the bias against long chains.

## How it was fixed and run

Fixed in commit ba37ac67, while the pilot ran and before its output was read: the split of the data (`split.R`), the arms, and the two stages. An arm goes on from the screen if its real error ratio is below 1 by at least 1 SE, the simulated one not above 1 by more than 2 SE, and it takes at most 1.5 times the time or has a lower real error than the default in the same time. The value chosen must meet a and c on the whole choosing half before it is judged. Splits of the same records are corrected after Nadeau and Bengio (2003).

Changed after the results: `noise.R` was added, and a fault in `analyze.R` that printed empty rows in the table of losses was repaired (no number changed).

About 45 minutes with 6 processes, 3 MB of raw results, bartMachine from commit b4059713. To rerun, from the repository root (finished units are kept):

    run() { R_LIBS=<library> scripts/dev/run_copy.sh <raw>/runs calibration/warm_start_default/study.R <raw>/$1 $PWD <data dir of ../stationary_prior/fetch_data.R> "${@:2}"; }
    run screen screen 1 6
    run screen_more screen 7 8 w0,w5,T5,f0,f5
    run choose choose 1 8 w0,w5,T5,f0,f5
    cd calibration/warm_start_default
    Rscript analyze.R <raw>/screen split.csv results screen
    Rscript analyze.R <raw>/screen,<raw>/screen_more,<raw>/choose split.csv results choose
    Rscript noise.R <raw>/screen results

Files: `setup.R` (arms and one unit; data and metrics are those of `../num_chains/setup.R`), `study.R`, `split.R`, `split.csv`, `analyze.R`, `noise.R`, `results/`.
