# Why heteroskedastic BART predicts `auction_verification` badly

**The chains are too short, and until they have converged they take a jump of the mean for noise.** On this data set (OpenML-CTR23, task 361236) the held-out RMSE of `heteroskedastic = TRUE` is 3.05 (0.15) times that of the
constant variance at the default length. It is 0.88 (0.12) times after a burn-in of 100,000, and 0.43 (0.02) after 25,000 iterations that start at a constant variance. The posterior is therefore not the cause, nor is it a bug: stochtree's
heteroskedastic model does the same (2.74 (0.16)). A floor on the noise does not help (3.10 (0.16)), a smaller `variance_prior_sd` hardly.

2,620 fits, 10 random splits of each data set (those of `../hetero_noise_collapse`), 4 chains, 1000 kept draws. 20 failed, all models of log(y) on socmob, whose response has zeros; none has non-finite draws. GitHub runs 53021060996 (1,720 fits),
53030180314 (690: models of log(y), the floor and three longer settings, which replace those of the first run) and 53031637917 (210). This is a diagnosis: there was no rule beforehand. Tables: `results.txt`; the worst rows: `results_rows.txt`.

## What happens
- The response is the time a program takes, 78 to 44,130, with almost no noise. It falls off a cliff: for product 2 without a winner (and b1 above 0) the median is 32,553 at price 79 and 6,305 at price 80, 12 of 2,043 rows; for product 1 it falls from 15,717
  to 265 at price 90. **20 of 543 held-out rows make 83 to 86% of the squared error, and the five worst are the price of 80**: predicted 25,200 to 32,300 instead of 5,500 to 7,200, with s(x) of 11,000 to 16,000.
- At the start f does not have the cliff yet. The variance forest explains those residuals by a large s(x), the mean then weighs these rows by 1 / s^2(x), and the split that would find the cliff gains little. The large responses suffer
  as a whole: s(x) is 0.24 sd(y) there, 0.009 elsewhere.
- **The posterior prefers the other explanation**: the log density of the training data per row is -6.69 at the default, -5.45 after 100,000 and -5.40 from the good start after 25,000. The held-out one goes from -6.63 to about -5.5.

| auction_verification, against the constant variance at the default length | RMSE | CRPS | s(x) of the large responses / sd(y) | median R-hat of f |
|---|---|---|---|---|
| constant variance, burn-in 2,500 | 0.480 (0.021) | 0.383 (0.010) | 0.025 | 1.40 |
| constant variance, 25,000 | 0.445 (0.031) | 0.319 (0.014) | 0.020 | 1.27 |
| heteroskedastic, 250 (the default) | 3.047 (0.150) | 1.526 (0.056) | 0.238 | 1.50 |
| 2,500 | 2.684 (0.134) | 1.251 (0.035) | 0.182 | 1.91 |
| 25,000 | 1.397 (0.182) | 0.464 (0.040) | 0.043 | 2.08 |
| 100,000 | 0.882 (0.121) | 0.297 (0.016) | 0.027 | 1.72 |
| first half of the burn-in at a constant variance: 250 | 2.346 (0.085) | 1.278 (0.025) | 0.216 | 1.66 |
| 2,500 | 0.699 (0.046) | 0.388 (0.012) | 0.046 | 1.92 |
| 25,000 | 0.431 (0.025) | 0.240 (0.010) | 0.023 | 1.59 |

The first row shows that the constant variance is not converged at the default length either: 2,500 iterations halve its RMSE.

## The candidates
- **Weights or signal taken for noise?** Both, one feeding the other. With the variances held fixed at those of the default fit, the mean forest alone does as badly after 2,500 iterations (2.77 (0.14)) and still at 25,000 (1.68 (0.16)); held at
  those of the good start, it reaches 0.98 (0.13). Cutting the range of the fixed variances to a factor of 100 does not help (2.93 (0.14)), though the chains then move freely (17% of the moves accepted, R-hat 1.13). So the large s(x) of the rows that matter does the harm, not
  mainly a mean frozen by the tiny s(x) elsewhere: 6.4% of the moves are accepted, against 11% with a constant variance.
- **The prior and the size of the model**: `variance_prior_sd` 0.75: 2.96, 0.3: 2.53; 5 variance trees: 2.81; at 2,500 iterations k = 1: 2.32, 200 trees: 2.73; `change_any_node`: 2.76; without the sparse prior: 2.66. None is a remedy.
- **The prior estimate of sigma** (`sig_sq_est` from a constant-variance fit instead of the regression): 2.98, and 1.46 after 25,000. No remedy either.
- **log(y)** with a constant variance is as good here (0.50 (0.03) at 2,500, CRPS and log density better); with a varying noise it has the same trouble.

## The other data sets
RMSE against the constant variance at the default length:

| | heteroskedastic, 250 | 25,000 | from a constant variance, 25,000 | constant, 25,000 | cause |
|---|---|---|---|---|---|
| fps_benchmark | 1.42 (0.06) | 0.78 (0.03) | 0.78 (0.02) | 0.69 (0.01) | the same: gone in long chains |
| naval_propulsion_plant | 1.42 (0.04) | 0.82 (0.02) | 0.76 (0.02) | 0.74 (0.02) | the same |
| energy_efficiency, diamonds, kings_county, superconductivity | 1.07 to 1.15 | 0.91 to 1.03 | 0.81 to 1.02 | 0.79 to 1.02 | mostly the same |
| video_transcoding | 1.62 (0.09) | 1.29 (0.06) | 1.23 (0.05) | 0.97 (0.02) | partly: a rest stays |
| socmob | 1.36 (0.10) | 1.19 (0.09) | 1.17 (0.09) | 0.95 (0.02) | partly |
| abalone | 1.01 | 1.01 | 1.01 | 1.01 | none |

Even converged, the constant variance often has the lower RMSE; that is the usual exchange (`../variance_prior_sd`). What stays on video_transcoding and socmob is larger: rows with large, noisy responses count less for the mean. The log density of the heteroskedastic model is far
better there (-1.2 against -3.4 and -2.4 against -6.9 per row at 25,000), its CRPS is not (0.91 against 0.83 and 0.98 against 0.96). Models of log(y) are best on video_transcoding (RMSE 0.63 to 0.74) and fps_benchmark (0.16 to 0.17 with a constant variance).

## What a user should do
Compare with a constant variance by the held-out RMSE. If the heteroskedastic model predicts clearly worse, the noise is probably standing in for signal: look at the R-hat of f, which is 1.5 to 2 here (it does flag this, though not at every jump: `hetero_mean_first`, on its
branch, saw 1.04), and at where s(x) is large. Then lengthen the burn-in to 25,000 or more, or use the constant variance, also with a burn-in of 2,500, or model log(y) with a constant variance if the response spans orders of magnitude.

## Should the package change?
No bug, so no fix. The one thing that helped at an affordable length is a start at a constant variance: `constant_variance_share = 0.5` of the branch `hetero-mean-first`, which was not merged. This is new evidence for it, from real data: at a
burn-in of 2,500 the RMSE is 0.70 instead of 2.68 here, 0.94 instead of 1.00 (fps_benchmark), 0.88 instead of 0.96 (naval_propulsion_plant); it is lower on 8 of the 10 data sets and equal on abalone and diamonds. At 250 it helps little. That study's harm on r_cpu stands. The maintainer decides.

**Seen on the way, a trap in the package:** `response_transform = "log"` with `heteroskedastic = TRUE`. `predict()` gives the posterior mean of exp(f + s^2(x) / 2), and s^2(x) has the tail of an inverse gamma variable, for which this mean does not exist: rare draws rule it. With a constant variance the tail is too thin to matter. On this data set its RMSE is 4e7 to 1e97 times that of the
constant model, on superconductivity 6e4 to 8e13 times, while the median exp(f) is fine (2.6 and 1.07). A floor does not cure it. Its intervals are not affected. To see it: the settings "log(y), hetero" of `study.R`, column "RMSE of predict()".

## Not verified
Whether all chains have converged at 100,000 (the R-hat of f says no: 1.72), so which share of the posterior each explanation has; other splits' rows than two; more than 2,000 rows; long chains with 200 trees; why socmob keeps its gap.

Files: `study.R`, `analyze.R`, `rows.R`, `diagnostics.patch` (not for the package: holds the variances, writes a trace), over `../hetero_noise_collapse/floor_prototype.patch`.
