# Should the default be 8 chains? (2026-12-30)

**Verdict by the rule fixed beforehand: no. Not 8, and not 4 either.** On simulated data more chains are clearly better. On 77 real data sets the average gain is small and not certain (8 chains against today's 1: error ratio 0.979, SE 0.013), one data set gets 36% worse, and spending the same work on
2 or 4 longer chains does at least as well there.

What speaks for more chains all the same:

- **Regression gains, classification does not.** Real regression: 0.933 (SE 0.017) with 8 chains, 0.945 (0.015) with 4, better on 33 and 32 of 35 data sets. Real classification: 1.020 (0.016) and 1.016 (0.014).
- **Today's single chain has prediction intervals that are too narrow on real data**: coverage 0.928 on average and below 0.93 on 17 of 35 data sets. With 4 chains 0.954, with 8 chains 0.958.
- **The same model comes out more alike from seed to seed**: the spread of the predictions over seeds is 0.53 of today's with 8 chains and 0.66 with 4; that of the inclusion proportions 0.49 and 0.63.

What speaks against: more chains with the same 1,000 draws means short chains that all stop at iteration 250. Where BART needs a longer burn-in (little noise), averaging many unfinished chains is worse than one longer chain.

**For users with one core** the rule gives no reason to change either: keep 1 chain. 4 chains cost 1.3 to 1.6 times the time and 8 cost 1.9 to 2.3 times. **A lead, not a result**: 4 chains *with 2,000 draws* (or 2 chains with 2,500) met condition a against 1 chain. They were in the study as comparisons for equal work, not as candidates.

## The rule

| condition | 8 against 1 | 8 against 4 | 4 against 1 |
|---|---|---|---|
| a. error ratio below 1 by 2 SE, simulated (12 functions) | 0.853 (0.039) yes | 0.968 (0.013) yes | 0.881 (0.029) yes |
| a. the same, real (77 data sets) | 0.979 (0.013) **no**, 1.6 SE | 0.996 (0.004) **no**, 1.1 SE | 0.983 (0.011) **no**, 1.5 SE |
| a. no data set loses more than 2% beyond its noise | **no**: `auction_verification`, `irish` | yes | **no**: `auction_verification` |
| b. coverage of prediction intervals within 0.93 to 0.97 | yes: 0.961 simulated, 0.958 real | yes | yes: 0.958, 0.954 |
| b. interval score of f not worse | 0.891 (0.037) yes | 1.015 (0.005) **no** | 0.878 (0.039) yes |
| c. as good as the same work on fewer, longer chains | simulated yes, real **no** (section 2) | | not tested at exactly the work of 4 chains |

Error is the RMSE of f (simulated), the RMSE of y (real regression) or the root of the Brier score (real classification; of P(y = 1) against the truth when simulated). Ratios are geometric means; the SE is over data sets. A data set loses if the lower one-sided 95% limit of its ratio is above 1.02, with the variance of repeated splits
corrected for shared records (Nadeau and Bengio).

- `auction_verification` (2,043 records, almost no noise): RMSE 520 with 1 chain, 711 with 8, and 372 with one chain of 2,750 draws. `irish`: the Brier score is 0.0002 with 1 chain and 0.0006 with 8, so that loss is of no practical weight. On 16 new splits both came back: 8 chains 1.36 (0.21) and 1.59 (0.26).
- The verdict does not hang on them: the 10% trimmed mean is 0.975 for 8 chains and 0.980 for 4, the median 0.989 for both. The typical real data set changes by 1%.

## 1. How many chains, with the same number of draws

Error ratio to 1 chain (SE), burn-in 250, 1,000 draws in total (1,500 for a binary response):

| chains | simulated, 12 | real, 77 | real regression, 35 | real classification, 42 |
|---|---|---|---|---|
| 2 | 0.938 (0.018) | 0.992 (0.007) | 0.965 (0.008) | 1.016 (0.010) |
| 4 | 0.881 (0.029) | 0.983 (0.011) | 0.945 (0.015) | 1.016 (0.014) |
| 8 | 0.853 (0.039) | 0.979 (0.013) | 0.933 (0.017) | 1.020 (0.016) |
| 12 | 0.839 (0.043) | 0.975 (0.013) | 0.933 (0.019) | 1.012 (0.016) |
| 16 | 0.831 (0.044) | 0.978 (0.014) | 0.932 (0.019) | 1.018 (0.019) |

The gain on simulated data is that of Friedman #1 and its relatives (0.63 at n = 5,000 to 0.82 at n = 200 with 8 chains) and of the sparse function (0.82). On step and linear functions it is 2 to 6%, on binary responses nothing. In log loss real classification does not change (8 against 1: -0.0008, SE 0.0011).

## 2. The same work, spent differently

8 chains take 2,000 + 1,000 = 3,000 iterations. Error of 8 chains relative to each alternative with that work:

| alternative | simulated | real |
|---|---|---|
| 1 chain, 2,750 draws | 0.896 (0.039) | 1.010 (0.017) |
| 1 chain, burn-in 2,000, 1,000 draws | 0.844 (0.047) | 1.005 (0.022) |
| 2 chains, 1,250 draws each | 0.947 (0.027) | 1.023 (0.012) |
| 4 chains, 500 draws each | 0.979 (0.014) | 1.014 (0.008) |

And against today's 1 chain:

| way | work | simulated | real | coverage of y, real |
|---|---|---|---|---|
| 2 chains, 1,250 draws each | 3,000 | 0.900 (0.016) | 0.958 (0.008) | 0.946 |
| 4 chains, 500 draws each | 3,000 | 0.871 (0.028) | 0.966 (0.009) | 0.955 |
| 8 chains, 250 draws each | 4,000 | 0.840 (0.036) | 0.969 (0.011) | 0.959 |
| 8 chains, burn-in 100 | 1,800 | 0.857 (0.042) | 1.012 (0.018) | 0.961 |
| 8 chains, burn-in 150 | 2,200 | 0.856 (0.042) | 0.996 (0.016) | 0.960 |
| 2 chains, 375 draws each | 1,250 | 0.945 (0.018) | 0.996 (0.011) | 0.945 |
| 4 chains, burn-in 100, 213 draws each | 1,250 | 0.891 (0.033) | 1.002 (0.015) | 0.957 |

- The first two rows are the lead: below 1 by more than 2 SE on both, and no data set with a loss beyond its noise. 4 x 500 is also better than 4 x 250 (simulated 0.988 (0.005), real 0.982 (0.006)). They double the draws, so the model takes about twice the memory and twice the time to predict. This was seen in the results and needs a
  confirmation on other data before it is a recommendation.
- A shorter burn-in is a bad way to pay for more chains: real losses up to a factor of 2.
- With the work of today's default, more chains gain in the simulations and nothing on real data.

## 3. Intervals

| chains | coverage of f, simulated | lowest function | interval score of f / 1 chain | coverage of y, simulated | coverage of y, real | real data sets below 0.93 | interval score of y, real / 1 chain |
|---|---|---|---|---|---|---|---|
| 1 | 0.926 | 0.80 | 1 | 0.940 | 0.928 | 49% | 1 |
| 2 | 0.960 | 0.92 | 0.901 (0.032) | 0.950 | 0.946 | 14% | 0.928 (0.018) |
| 4 | 0.979 | 0.97 | 0.878 (0.039) | 0.958 | 0.954 | 11% | 0.903 (0.027) |
| 8 | 0.986 | 0.97 | 0.891 (0.037) | 0.961 | 0.958 | 6% | 0.897 (0.031) |
| 16 | 0.990 | 0.98 | 0.908 (0.034) | 0.963 | 0.961 | 6% | 0.900 (0.035) |

One chain covers f too little, from 4 chains on the intervals cover too much. The interval score is best at 4 (f) and at 4 to 8 (y).

## 4. Time, memory

Seconds for a fit (median of 5, on a busy machine; the machine has 12 threads, and another job ran beside it):

| data | cores | 1 chain | 4 | 8 | 16 | 1 chain, 2,750 draws |
|---|---|---|---|---|---|---|
| Friedman, n = 200 | 1 | 0.11 | 0.18 | 0.25 | 0.41 | 0.26 |
| | 4 | 0.13 | 0.05 | 0.09 | 0.13 | 0.27 |
| | 8 | 0.12 | 0.07 | 0.08 | 0.12 | 0.31 |
| Friedman, n = 1,000 | 1 | 0.24 | 0.34 | 0.56 | 0.86 | 0.60 |
| | 4 | 0.23 | 0.12 | 0.15 | 0.28 | 0.62 |
| | 8 | 0.24 | 0.15 | 0.16 | 0.26 | 0.63 |
| Friedman, n = 5,000 | 1 | 0.98 | 1.53 | 2.05 | 3.61 | 2.32 |
| | 4 | 0.93 | 0.50 | 0.77 | 1.20 | 2.52 |
| | 8 | 1.02 | 0.54 | 0.64 | 1.16 | 2.29 |
| binary, n = 1,000 | 1 | 0.66 | 0.87 | 1.24 | 1.85 | 1.24 |
| | 4 | 0.67 | 0.30 | 0.38 | 0.59 | 1.37 |
| | 8 | 0.66 | 0.28 | 0.36 | 0.51 | 1.40 |

- On one core 8 chains cost about twice the time of 1; from 4 cores on they are faster than a single chain. But a user who has set 4 cores already gets 4 chains today.
- With the same draws, the size of the model in memory (1.6 against 1.8 MB for n = 1,000), of the file (1.34 against 1.39 MB) and the time to predict do not change with the number of chains.

## 5. Spread over seeds

10 data sets, 20 seeds each, the same training data. SD over seeds relative to 1 chain (geometric mean):

| | 2 chains | 4 | 8 | 16 | 1 chain, 2,750 draws | 4 x 500 |
|---|---|---|---|---|---|---|
| predictions | 0.80 | 0.66 | 0.53 | 0.42 | 0.82 | 0.57 |
| test error | 0.81 | 0.63 | 0.44 | 0.36 | 0.84 | 0.53 |
| inclusion proportions (splits) | 0.81 | 0.63 | 0.49 | 0.38 | 0.87 | 0.59 |
| inclusion proportions (trees) | 0.79 | 0.63 | 0.50 | 0.39 | 0.84 | 0.59 |

The means of the inclusion proportions hardly change. This is where many chains do most, and where one longer chain does little.

## 6. The kinds whose defaults follow

8 splits or replicates each, error relative to 1 chain:

| | 4 chains | 8 chains |
|---|---|---|
| heteroskedastic, simulated | 0.809 (0.011) | 0.754 (0.018) |
| heteroskedastic, abalone / white wine / California housing | 1.005 (0.006) / 0.989 (0.009) / 1.000 (0.012) | 1.002 (0.006) / 0.991 (0.006) / 1.000 (0.009) |
| multiclass, glass / iris / waveform | 1.006 (0.007) / 0.97 (0.04) / 1.008 (0.008) | 1.002 (0.007) / 0.97 (0.04) / 1.002 (0.005) |

A gain in the simulation, no change on real data, no harm.

## 7. What a change would break

Every seeded result without a given `num_chains` changes on a machine with another number of cores than the new default. Not judged here, only counted:

- **R tests**: 162 of 227 calls of `bartMachine()`, `build_bart_machine()` and `bartMachineCV()` in `R/tests/testthat` name no `num_chains` (a count in the text of the tests; helpers were not followed). The fixtures have one such call of 3, `bindings/reference/*.R` one of 8. `test-fingerprints.R` names it in its fits and is not affected.
- **Vignette**: it sets 4 cores, so its fits without `num_chains` have 4 chains now and would have the new number. All outputs change if that is not 4, and with them `bindings/vignette/` and the vignettes of the other languages.
- **The C interface and the 13 languages**: `num_chains = 0` means one chain per thread (`bindings/c/bart.h`), with documentation in every language.
- **Users**: a fixed default would make seeded models independent of the number of cores, which they are not today; those with more cores than the default would get fewer chains than now.

## Limits

- The 12 functions are not a sample of anything: 6 of them are Friedman #1 in some form, which gains most in regression. The real data say more about what users see.
- 77 real data sets (all 35 of OpenML-CTR23 and the 42 of PMLB with at least 250 records), at most 3,000 records each, 8 random 80/20 splits. Several PMLB sets are small logical puzzles with hardly any error, where ratios are erratic.
- The split into regression and classification was in the analysis from the start, but the rule is about all real data together. A default for regression only would be a new question.
- "Better than" is about means over data sets. Data sets of n > 3,000 were only simulated.

## How to rerun

    R_LIBS=<library> calibration/num_chains/run_all.sh <raw results dir> <data dir of ../stationary_prior/fetch_data.R>

About 2.5 hours with waiting, 6 processes, 9 MB of raw results. Finished units are kept. Fixed before the pilot: the arms, data, metrics and the rule. Changed after the pilot: a multiclass model gets 1,000 draws, its default, not 1,500. Written after the results were seen: `extra.R` and the 16 new splits of two data sets.

Files: `setup.R` (arms, data, metrics), `study.R`, `seeds.R`, `timing.R`, `analyze.R`, `extra.R`, `results/` (all tables; `analysis.txt` and `extra.txt` are the printed output).
