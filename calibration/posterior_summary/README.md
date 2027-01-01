# The mean, the median or the mode of the posterior draws as the prediction of a model of log(y)

**Recommendation: the median for `response_transform = "log"` with `heteroskedastic = TRUE`; the mean, the default, otherwise.** With a varying noise a few extreme draws made the mean useless on 3 of 11 real data sets, which the median of the same draws was not.
The mode is as safe from such draws, but it is noisier and had a higher RMSE than the median in 21 of 28 cases. `predict()` warns where a few draws rule the mean. This is the evidence for `summarize_posterior_via` (2.4.0).

GitHub run 53127255017 (commit d4e9885c, whose seeded results are those of the branch's end). Every number below is from the files `results_*.txt` of that run, except those marked "computed from `study.rds`" (not kept here; `study.R` writes it again).

## Why the mean fails
A model of log(y) predicts E(y | x) = exp(f(x) + s^2(x) / 2), a draw D of it for every draw of f and s^2. The leaves of the variance trees have inverse gamma priors, and so the posterior of s^2(x) has a polynomial tail. The expectation of exp(s^2(x) / 2) is then infinite:
the posterior mean **does not exist**, and the average of the draws estimates nothing. Where little data hold s(x) down, one draw in a thousand can be larger than all others together by many orders of magnitude. Strictly the same is true of a constant sigma^2, but its
tail has n + nu degrees of freedom, and no draw came near it: the warning counted no row of any model with a constant noise. The median and the mode exist always.

## What was compared (`study.R`, `results_study.txt`)
Eleven real data sets with y > 0 (`boston` is a twelfth in `common.R`, for which GitHub has no file) and three simulated ones whose E(y | x) is known, 5 random splits each, at most 800 rows to fit and 400 to predict, 4 chains, otherwise the defaults. Of the same draws: the mean,
the median, the mode (the peak of a Gaussian kernel density), the geometric mean, and exp(median of f), which estimates the median of y and not its mean. RMSE against y, or the true E(y | x) for simulated data, relative to the *mean of the model with a constant noise*
(geometric mean over the splits; below 1 is better):

| Data | constant noise: median | mode | varying noise: mean | median | mode |
|---|---|---|---|---|---|
| auction_verification | 0.929 | 0.952 | 1.02e10 | 13.1 | 7.65 |
| fps_benchmark | 0.267 | 0.186 | 5,050 | 0.585 | 0.318 |
| superconductivity | 0.941 | 0.972 | 748 | 0.856 | 0.877 |
| sim_vary (noise 0.1 to 1.2) | 0.999 | 1.04 | 2.02 | 0.610 | 0.581 |
| cars | 1.00 | 1.00 | 0.992 | 0.998 | 1.01 |
| concrete | 0.998 | 1.05 | 0.922 | 0.925 | 0.967 |
| cps88wages | 0.999 | 1.00 | 1.00 | 1.00 | 1.00 |
| cpu | 0.902 | 0.839 | 0.962 | 1.06 | 1.11 |
| health_insurance | 0.999 | 1.00 | 1.07 | 1.02 | 1.01 |
| kings_county | 1.01 | 1.03 | 1.01 | 1.03 | 1.07 |
| parkinsons | 1.00 | 1.03 | 1.19 | 1.17 | 1.19 |
| video_transcoding | 0.994 | 1.06 | 1.03 | 1.03 | 1.08 |
| sim_const (noise 0.5) | 0.986 | 1.03 | 1.03 | 1.01 | 1.05 |
| sim_small (noise 0.05 to 0.35) | 1.03 | 1.23 | 0.861 | 0.872 | 1.01 |

- **With a varying noise** the mean's largest prediction was up to 4e26 times the largest response (auction), and up to 1.4% of its predictions lay outside their own 95% credible interval (superconductivity). The mode's never did; the median's cannot.
- **What the median costs where the mean is fine**: an RMSE at most 2% higher, but on cpu (53 rows to predict) 10%, and with a constant noise 3% on sim_small. Its level (mean prediction / mean target) is at most 5 points below the mean's with a constant noise.
- **The mode** has a higher RMSE than the median in 21 of the 28 cases, by up to 6%, and by 16% and 20% on sim_small (computed from `study.rds`). It is the better one where the draws of the chains disagree or a few are extreme (auction, fps). It is biased low for skewed posteriors:
  0.92 of the level of the target for sim_vary with a constant noise, where the mean has 1.01.
- **The median does not repair the model.** On auction_verification it is 13 times worse than the model with a constant noise, and its largest prediction 22 times the largest response. Compare the two by `k_fold_cv()`.
- With a constant noise the means of fps and auction are worse than the medians without any row that the warning counts: not a tail of a few draws, but, it seems, chains that disagree (fps: two pairs of chains differ by 0.74 posterior sds in the mean, 0.46 in the median).
  The warning is not about that; `bart_machine_convergence_diagnostics()` is.

## How the mode is estimated (`mode.R`, `results_mode.txt`)
The half-sample mode and the peak of a kernel density, on six problems with the three kinds of model, 3 splits. The kernel had the lower RMSE, or the same to three digits, in 14 of 15 cases (fps with a varying noise: 0.261 against 0.236), and it moved less between two pairs of chains in 12 of 15. It took 0.112 s
for 300 rows in R against 0.035 s. The engine has the kernel: bandwidth 0.9 min(sd, IQR / 1.34) S^(-1/5), 512 points (`R/src/bart_summaries.cpp`).

## How the check behind the warning was chosen (`warning.R`, `results_warning.txt`)
A 95% credible interval per row would need a sort. The effective number of draws, (sum of D)^2 / sum of D^2, needs one pass: it is S if all draws are equal and 1 if one of them is everything. A row is *bad* here if its mean is more than twice its median. 7 problems, 2 splits each, a varying noise, 184 bad rows:

| Check | Rows flagged | Bad rows among them |
|---|---|---|
| largest draw over 10% of the sum | 192 | 158 of 184 |
| **effective number below 10% of the draws** | 222 | **169 of 184** |
| effective number below 25% of the draws | 294 | 180 of 184 |

10% was taken: it finds more of the bad rows than the largest draw, and on concrete and sim_const no check flagged a row. The 53 flagged rows that are not bad still have a mean that rests on a few draws. The count took at most 1 ms of a `predict()` of 47 to 88 ms.

## Limits
- The defaults, 4 chains of 250 kept draws, one size of data. By the argument above more draws do not help the mean (not tried): the longer the chain, the more extreme the largest draw.
- "Bad" is a convention, and the warning misses rows whose mean is only moderately too large. It looks at models of log(y) only.
- The RMSE favors the mean by design. With absolute errors the median would look better.
- The share of warned rows of cpu is NA in `results_study.txt`: `study.R` then took another warning, of factor levels that the rows to fit did not have, for this one (since fixed).
- 5 splits; differences of a percent or two between summaries are within what the splits vary. The random splits of cpu leave 53 rows to predict.
