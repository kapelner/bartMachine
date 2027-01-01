# Calibration of the additions to the sampler and the second forests (2.3.0)

The components are in `calibration/study_sampler.R`, run by `calibration/run_study.R --component <name>` and in the CI workflow
`calibration-study.yml` (full size: 200 trees, 4 chains, 30 replicates, n = 500 and 2000, 1000 test rows). The CSVs here are a
**local run at reduced size**, to check that every component works and to get first numbers:

```
R_LIBS=<private install>:<comparators> BART_STUDY_SAMPLER_N=500 BART_STUDY_NUM_TREES=50 BART_STUDY_NUM_CHAINS=2 BART_STUDY_FOLDS=10 \
  scripts/dev/compute_slot.sh --threads 6 Rscript calibration/run_study.R --component <c> --reps 10 --competitor-reps 5 --cores 2
```

(sim-bcf: `--competitor-reps 3`.) sim-linear-part, sim-aft, sim-ordinal and sim-bcf were rerun in branch v2.3.0b-calfix with the merged
defaults of 2.3.0 (`sparse = TRUE`, `sample_k` for binary classification); sim-grouped, sim-heteroskedastic-forest and
bench-forestfires-hetero are still the earlier run from the working tree of branch v2.3.0-sampler (base 80fe789, uncommitted edits, the old defaults),
stochtree 0.4.5, stan4bart, dbarts, BART and bcf as installed on the machine (bcf 2.x into a private library). Means over
the replicates with standard errors (se); `k` replicates. Coverage is of 95% intervals against the simulation's truth.

## sim-linear-part (n = 500, 10 predictors; rerun with the merged defaults, 2.3.0b)

| setting | fit | RMSE of f | CI coverage of f | PI coverage of y | beta coverage | k |
|---|---|---|---|---|---|---|
| 3 x1 - 2 x2 + 2 sin(pi x3 x4) | bartMachine, linear part on x1, x2 | 0.186 (0.009) | 0.980 | 0.944 (0.003) | 0.95 (0.05) | 10 |
| | bartMachine without | 0.238 (0.010) | 0.969 | 0.943 (0.004) | | 10 |
| | stan4bart, x1 + x2 + bart(x3..x10) | 0.222 (0.011) | 0.968 | 0.953 (0.004) | | 5 |
| sim-linear (3 x1 - 2 x2 + x3 + 0.5 x4) | bartMachine, linear part on x1..x4 | 0.116 (0.008) | 0.998 | 0.949 (0.003) | 0.93 (0.04) | 10 |
| | bartMachine without | 0.169 (0.005) | 0.989 | 0.946 (0.002) | | 10 |
| | stan4bart, x1 + .. + x4 + bart(x5..x10) | 0.128 (0.006) | 0.993 | 0.943 (0.003) | | 5 |

The linear part lowers the RMSE of f by 22-31%, below stan4bart's; it does not change sim-linear's prediction-interval coverage much
(0.949 against 0.946). stan4bart now runs without random effects: it reads the formula from its call (to strip `bart()` for its
initial fit), so the adapter writes the formula into the call with `bquote()`; passed as a variable, the initial fit evaluated `bart()`
itself ("argument y.train is missing").

## sim-grouped (n = 500, 20 groups, b_g ~ N(0, 1), y = 10 sin(pi x1 x2) + 5 x3 + b_g + N(0, 1))

| fit | RMSE of f + b | CI coverage | PI coverage | seconds | k |
|---|---|---|---|---|---|
| bartMachine, random intercepts | 0.627 (0.017) | 0.963 | 0.948 (0.003) | 0.12 | 10 |
| bartMachine, group as a factor predictor | 0.658 (0.018) | 0.949 | 0.949 (0.004) | 0.07 | 10 |
| stan4bart (1 &#124; g) + bart() | 0.622 (0.011) | 0.962 | 0.936 (0.007) | 2.9 | 5 |
| dbarts::rbart_vi | 1.12 (0.06) | 0.740 | 0.852 (0.013) | 1.2 | 5 |

Correlation of the estimated and true intercepts 0.977 (0.003); the 95% interval of tau^2 covered the true 1 in 9 of 10 replicates.
(With more replicates it covered 0.78 to 0.80: the inverse gamma prior of 2.3.0 was the reason, and 2.4.0 has a half-Cauchy prior, `group_variance/`.)
(rbart_vi's test predictions are taken from `yhat.test` with the groups of the test rows; its low coverage may reflect our use.)

## sim-aft (n = 500, log T = 1 + sin(pi x1 x2) + x3 + N(0, 0.25); rerun with the merged defaults, 2.3.0b)

| setting | fit | RMSE of f | CI coverage of f | PI coverage of log T | k |
|---|---|---|---|---|---|
| heavy: C ~ Exp(mean 8), 62% censored | bartMachine, `censored` | 0.232 (0.012) | 0.983 | 0.946 (0.005) | 10 |
| | bartMachine ignoring the censoring | 0.951 (0.012) | 0.367 | 0.982 | 10 |
| | BART::abart | 1.36 (0.18) | 0.558 | 1.000 | 5 |
| light: C ~ Exp(mean 60), 14% censored | bartMachine, `censored` | 0.158 (0.005) | 0.990 | 0.947 (0.004) | 10 |
| | bartMachine ignoring the censoring | 0.225 (0.010) | 0.974 | 0.983 | 10 |
| | BART::abart | 0.159 (0.007) | 0.995 | 0.996 | 5 |

The abart shift is not in our adapter. Probes on one data set (n = 300, log T = 1 + 2 x1 + N(0, 0.25)): mean bias of abart's
`yhat.test` 0.007 with 11% censoring, -0.005 without censoring, but +0.83 to +0.98 with 58-64% censoring, whether its centring is
used (default `offset`, 1.23) or not (`offset = 0`, also with log times centred by hand: +0.81, +0.86); with the event indicator
reversed it is -0.54, so the documented convention (1 = event) is the one in use. `yhat.test` holds the log-time predictions
including the offset (abart's own survival curves use it as the mean of log T). bartMachine's AFT on the same data: bias 0.010. So
abart is biased under heavy censoring in this simulation; under light censoring the two agree (RMSE 0.159 and 0.158).

## sim-ordinal (n = 500, 4 levels; both truths, both links of bartMachine; rerun with the merged defaults, 2.3.0d)

| truth | fit | coverage of class probabilities (all / worst level) | log loss | RMSE of class probabilities | k |
|---|---|---|---|---|---|
| cumulative probit | bartMachine, probit link | 0.983 / 0.942 | 1.172 (0.009) | 0.0641 (0.0023) | 10 |
| | bartMachine, cloglog link | 0.902 / 0.769 | 1.184 (0.008) | 0.0741 (0.0024) | 10 |
| | stochtree (cumulative cloglog) | | 1.218 (0.011) | 0.0956 (0.0019) | 5 |
| cumulative cloglog | bartMachine, cloglog link | 0.962 / 0.904 | 1.161 (0.006) | 0.0645 (0.0025) | 10 |
| | bartMachine, probit link | 0.893 / 0.772 | 1.172 (0.005) | 0.0728 (0.0025) | 10 |
| | stochtree (cumulative cloglog) | | 1.182 (0.006) | 0.0803 (0.0034) | 5 |

The under-coverage of the wrong link is link misspecification: the point estimates are nearly unbiased in every level (|bias| <= 0.007 in a
4-data-set probe), but the extreme level on the link's light side is covered 0.77 (per-level coverage, widths and biases are in the CSV as
`prob_ci_coverage_level_k_*`, `prob_ci_width_level_k_*`, `prob_bias_level_k_*`). `ordinal_link = "cloglog"` (2.3.0d) fixes it on cloglog
data and beats stochtree's cumulative cloglog model in log loss and RMSE.

## sim-heteroskedastic-forest (n = 500)

| setting | fit | RMSE of f | PI coverage | PI coverage, noisiest third | RMSE of s(x) | k |
|---|---|---|---|---|---|---|
| s(x) = 0.25 + 2 x4^2 | bartMachine, variance forest | 0.522 (0.016) | 0.955 | 0.950 | 0.194 | 10 |
| | bartMachine, constant sigma | 0.674 | 0.931 | 0.819 | | 10 |
| | stochtree, variance forest | 0.578 | 0.931 | 0.946 | 0.189 | 5 |
| Friedman, 300 predictors, s = 1 | bartMachine, variance forest | 1.65 (0.04) | 0.972 | 0.972 | 0.613 | 10 |
| | bartMachine, constant sigma | 1.62 (0.02) | 0.970 | 0.970 | | 10 |
| | stochtree, variance forest | 1.93 (0.06) | 0.947 | 0.947 | 0.840 | 5 |

The variance forest fixes the under-coverage where the noise is largest (0.819 to 0.950) and lowers the RMSE of f by 23%. In the
300-predictor Friedman data it neither fixes nor worsens the over-covering prediction intervals (0.972 against 0.970).

## bench-forestfires-hetero (datasets/r_forestfires.csv, 10 folds)

| fit | RMSE | PI coverage | PI width |
|---|---|---|---|
| bartMachine, variance forest | 47 (15) | 0.905 (0.017) | 70 |
| bartMachine, constant sigma | 72 (11) | 0.938 (0.010) | 123 |
| stochtree, variance forest (5 folds) | 58 (30) | 0.919 (0.027) | 65 |

The skewed, mostly-zero response: the intervals are 43% narrower but cover less than 0.95 — a variance model alone does not make a
skewed response normal.

## sim-bcf (n = 500, the DGP of Hahn et al. 2020 with the true propensities; with the merged defaults, 2.3.0b)

| setting | fit | ATE bias | ATE covered | CATE RMSE | CATE coverage | seconds | k |
|---|---|---|---|---|---|---|---|
| homogeneous (tau = 3) | bartMachine BCF | -0.043 (0.056) | 0.9 | 0.280 (0.035) | 0.974 | 0.44 | 10 |
| | bartMachine S-learner (z and pi as predictors) | -0.019 (0.048) | 0.9 | 0.272 (0.029) | 0.981 | 0.11 | 10 |
| | stochtree::bcf | -0.109 (0.048) | 1.0 | 0.418 (0.011) | 0.971 | 8.2 | 3 |
| | bcf::bcf | -0.142 (0.041) | 1.0 | | | 9.3 | 3 |
| heterogeneous (tau = 1 + 2 x2 x4) | bartMachine BCF | -0.009 (0.059) | 0.9 | 0.676 (0.025) | 0.917 | 0.44 | 10 |
| | bartMachine S-learner | 0.002 (0.065) | 0.9 | 0.657 (0.046) | 0.895 | 0.08 | 10 |
| | stochtree::bcf | -0.103 (0.068) | 1.0 | 0.709 (0.023) | 0.908 | 7.5 | 3 |
| | bcf::bcf | -0.160 (0.100) | 1.0 | | | 9.6 | 3 |

bcf::bcf is recorded for the ATE only (the adapter reads its `tau` draws at the training rows). At n = 500 the S-learner is as good as
the BCF in both settings; the BCF's shrinkage toward a homogeneous effect is expected to matter more with stronger confounding and
smaller effects, which the CI run (n = 2000, 30 replicates, 200 trees) will show. Comparator threads are limited to 1 (`n_threads`,
`num_threads`); bcf::bcf's tree dumps go to a temporary directory.
