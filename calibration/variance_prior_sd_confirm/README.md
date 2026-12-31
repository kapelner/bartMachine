# `variance_prior_sd`: 1 against the default 1.5, once more, on new data

**By the rule fixed beforehand, 1.5 stays, and this time the evidence is firm.** On 65 real data sets that no study of the question had used, 1 does not predict better: the CRPS is 1.0023 (0.0009) times that at 1.5, where the rule asked for a
clearly lower one. The log density is lower by 1.04 (0.22) x 100. The RMSE is the same, 0.9991 (0.0013): the gain of 1.3% (0.6) on the 42 earlier real data sets was not confirmed. A clear gain remains only in simulations where the mean jumps in a few rows.

`../variance_prior_sd/README.md` had left this open. The rule is in the header of `analyze.R`, committed (1c7581f8) before any fit of the study and not changed since. 52,480 fits (6,560 splits or replicates of 98 problems), none failed, none with a value that is not finite:
GitHub run 53017707776. All tables: `results.txt`; what was looked at afterwards: `results_after.txt`.

## Results
1 against 1.5 with the same seed and rows; ratios of CRPS and RMSE, differences of the others; standard errors over problems in parentheses.

| problems | mean trees | CRPS | RMSE | log density x 100, trimmed | coverage of y in the noisiest third, points |
|---|---|---|---|---|---|
| **65 real data sets** | 50 | 1.0023 (0.0009) | 0.9991 (0.0013) | -1.04 (0.22) | -0.51 (0.08) |
| | 200 | 1.0011 (0.0013) | 0.9971 (0.0025) | -1.27 (0.43) | -0.55 (0.09) |
| **24 simulations** | 50 | 0.9879 (0.0034) | 0.9691 (0.0098) | 0.26 (0.09) | -0.52 (0.11) |
| | 200 | 0.9778 (0.0078) | 0.9556 (0.0160) | 0.74 (0.23) | -0.43 (0.11) |
| constant noise (4) | 50 | 0.9971 (0.0013) | 0.9982 (0.0010) | 0.43 (0.16) | |
| varying noise (10) | 50 | 0.9977 (0.0010) | 0.9977 (0.0009) | -0.02 (0.10) | -0.59 (0.13) |
| jumps of the mean in 1 to 5% of the rows (6) | 50 | 0.9669 (0.0078) | 0.9065 (0.0211) | 0.51 (0.25) | |
| both (4) | 50 | 0.9865 (0.0062) | 0.9672 (0.0115) | 0.37 (0.20) | -0.34 (0.15) |
| real, 1.5 with another seed | 50 | 1.0012 (0.0005) | 1.0012 (0.0007) | -0.07 (0.05) | -0.06 (0.03) |
| real, constant variance | 50 | 1.0510 (0.0116) | 1.0122 (0.0055) | -13.90 (2.82) | -5.43 (0.42) |

| criterion | | |
|---|---|---|
| P, primary: CRPS clearly lower, real data | **fails** | 1.0023 (0.0009); without any one data set 1.0018 to 1.0025; median 1.0002 |
| A: RMSE not higher, real data | holds | 0.9991 (0.0013) |
| B: trimmed log density not lower by more than 1 | **fails** | -1.04 (0.22) |
| C: coverage in the noisiest third | holds | 0.32 (0.08) points farther below 95% on real data, 0.45 (0.12) in simulations; on no problem clearly by more than 3 |
| D: CRPS in simulations not higher | holds | 0.9879 (0.0034) |
| E: no problem clearly worse by more than 3% | holds | the worst is tecator, 1.037 (0.085), not clear |
| F: the same with 200 trees | **fails** | CRPS 1.0011 (0.0013), trimmed log density -1.27 (0.43) |

## How to read it
- **There is no gain on real data that the study could have missed.** The standard error was 0.0009, not the 0.0031 expected: a CRPS lower by 0.3% would have been found with a probability of about 90%.
- **That 1 has the worse CRPS is not established.** 1.5 with another seed also comes out 0.12% "worse", by more than two standard errors, so differences of 0.1 to 0.2% are at the limit of what these standard errors can be trusted for. Against the
  mean of the two fits at 1.5 the ratio is 1.0017 (0.0009) with 50 trees and 1.0006 (0.0013) with 200.
- **The loss of log density is real** (chance alone gives -0.07 (0.05)), and small: 1% of the density of a response. It is largest where the response is skewed (-2.25 (0.65) on the 15 data sets with sd / IQR above 1, -0.64 (0.17) on the
  others): AutoBi, ceosal1, OnlineNews.
- **Coverage hardly differs.** In the noisiest third 94.8% at 1 and 95.3% at 1.5 on real data, 89.8% with a constant variance.
- **What a smaller value is for**: a small group of rows with a mean of its own. There the RMSE is lower by 9% (2), at 1% to 5% of the rows, and by up to 29% with 200 trees and n = 300. The constant variance does better still, so the advice of the help stays:
  a user who suspects this compares values, or both kinds of model, by `k_fold_cv()`.

## Data
- **65 real data sets** (`sources.csv`, with the reason for each candidate left out; `fetched.csv`: sizes and licences): 7 of PMLB, 7 of OpenML suites and 51 from R packages by Rdatasets, at fixed commits or data numbers. One row per person, house, firm or object; time series, repeated
  measurements and copies of data used before were left out by hand, and `duplicates.R` found only chance matches of single columns with the earlier ones (years, round prices). `pm10` and `no2` come from one study and are both kept. Rows that occur twice were kept once. At most 2000 rows per split, 75% training; 100 splits below 1000 rows, 40 otherwise.
- **9 data sets with many equal responses** (fewer than 20 values, or one with 10% of the rows) entered no criterion, as decided beforehand. On 8 of them 1 and 1.5 are within 2% in CRPS and RMSE. On **supreme** (70% of the responses equal) the heteroskedastic model breaks down with both: in 38 to 40
  of 40 splits its CRPS is over 3 times that of the constant variance, up to 4e9 times. That is a matter of the noise floor (`../hetero_noise_collapse`), not of this value: 1 does not repair it.
- **24 simulations** of new shapes (`study.R`), 300 and 1200 rows, 60 replicates.

## Doubts
- What was known when the rule was written: a CRPS of 0.998 (0.004) at 1 on 40 earlier real data sets. So a failure of P was the likely result, as the header of `analyze.R` says. The new data are more precise and lean the other way.
- The data sets are not a sample of anything: 10 are about pay, 8 about houses. If those of one field are not independent the standard error of the CRPS is 0.0010 instead of 0.0009, that of the RMSE 0.0021 instead of 0.0013.
- Before the commit of the rule one replicate of 6 problems was fitted locally to test the script. Only times and, by accident, the RMSE of f and two coverages of one constant-variance fit were seen.
- Not examined: other `k`, `sample_k`, other numbers of variance trees, more than 2000 rows, long chains, values between 1 and 1.5.

## If the default were changed nevertheless
- `DEFAULT_VARIANCE_PRIOR_SD` in `R/src/bart_augment.h` and `R/R/bart_package_sampler_additions.R`, and the defaults written out as 1.5: `bartMachine()`, `build_bart_machine()` and the additions in `R/R/`, two in `R/src/rcpp_bart.cpp` (then `RcppExports`), `bindings/cpp/bart.hpp`,
  `bindings/cpp/bart_extended_models.hpp`; the text of `bindings/c/bart.h` with its copies in `php/` and `swift/`; help, tests and signatures of the 13 languages; `R/man/`, `bindings/CONTRACT.md`.
- **The model file needs care**: a file without `variance_prior_sd` means 1.5, and writers leave the value out where it is the default. Readers would have to go on taking 1.5 for a missing value, and writers to name 1. Both use the same constant today.
- Seeded results of every heteroskedastic model: NEWS.md under corrections or changes, the `.bart` and text files of `bindings/reference/` made with `heteroskedastic` (`extended/`, `diagnostics/`, `studies/`, `checks/`) with `SHA256SUMS`, and the vignette with its outputs for the languages.
  `test-fingerprints.R` has no heteroskedastic fit.

Files: `sources.csv`, `fetch.R`, `fetched.csv`, `duplicates.R`, `study.R`, `analyze.R` (the rule), `after.R`, `workflow.yml` (starts nothing here; its header says how to run it).
