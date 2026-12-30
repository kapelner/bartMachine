# 200 trees with alpha = 0.3: new data, the components left out, and the individual causal effects (2026-12-29)

`../README.md` found 200 trees with alpha = 0.3 the closest candidate for another default prior, but it failed the rule on real regression. Before any change
of the default it asked for (a) a confirmation on real data it had not used, (b) the model components it had left out, and (c) an explanation of the low
coverage of the individual causal effects. This is that study. It changes no default and no engine code.

**Answers**

- **(a) The rule is met on the new data, but there is no gain.** On 43 regression sources the test RMSE of the candidate is 0.996 (SE 0.008) of today's at burn-in 250 (upper 95% limit 1.012, 1.02 allowed) and 0.995 (0.009) with
  long chains (1.013). Classification passes too. It takes 2.9 times as long in regression and 2.3 times in classification.
- **(b) Most components gain accuracy, but credible intervals lose coverage in the ordinal and in some multiclass settings**: from 0.98 to 0.83 at worst for the default multiclass method, and from 0.98 to 0.92 for the
  default ordinal link when the model is right (n = 500). Prediction intervals are fine nearly everywhere.
- **(c) The prior of the candidate allows few interactions, so the effects of the units are shrunk towards their average.** Its intervals cover 0.83 (0.009) instead of 0.95 (0.005). The loss is the units' whose effect is far from the average (0.59
  instead of 0.89), it is absent where all effects are equal, and giving the trees today's chance of a second split repairs 86% of it. The sparse prior, the number of trees and slow mixing are not the cause.

**Recommendation: keep today's default.** The candidate is not worse on real data, but it is no better there either, and it costs two to three times the time and coverage of credible intervals (individual effects,
ordinal and some multiclass probabilities). Its clear gains are in simulations only.

"Today" is the default of 50 trees with alpha = 0.95; "the candidate" is 200 trees with alpha = 0.3. SEs in parentheses. Ratios below 1 are better than today's default at burn-in 250 on the same data.

## (a) New real data

`results/real_families.csv`, `results/real_sources.csv`, `results/rule.txt`. SEs are between sources.

| | sources | burn-in 250: estimate | upper 95% limit | long chains: estimate | upper 95% limit | allowed | |
|---|---|---|---|---|---|---|---|
| regression, ratio of the test RMSEs | 43 | 0.996 (0.008) | 1.012 | 0.995 (0.009) | 1.013 | 1.02 | pass |
| classification, Brier score, difference | 32 | +0.0021 (0.0012) | 0.0044 | +0.0012 (0.0025) | 0.0060 | 0.01 | pass |
| classification, log loss, difference | 32 | +0.0030 (0.0012) | 0.0054 | +0.0019 (0.0024) | 0.0067 | 0.01 | pass |
| regression, coverage of 95% prediction intervals | 43 | 0.947 | | 0.935 | | at least 0.93 | pass |

The classification scores are shares of the constant prediction's score. Today's default covers 0.947 at burn-in 250 and 0.933 with long chains.

- **Medians and extremes, regression, burn-in 250.** The median source has 0.996. The candidate is worse by more than 5% on 4 sources and better by more than 5% on 4. Worst: `visualizing_soil`, 1.23 (0.10 over its folds), then `rabe_266`,
  1.07 (0.05). Best: `tecator`, 0.84 (0.10). With long chains `visualizing_soil` turns to 0.86, and the worst is `rabe_266`, 1.14 (0.07).
- **Classification is slightly worse at burn-in 250**: the log loss by 0.3% of the constant prediction's, 2.5 SEs, well inside the margin. Worst: `phoneme`, +0.022.
- **Interval score** of the prediction intervals, burn-in 250: 1.010 (0.009), so no gain there either.
- **Old and new sources together** (added afterwards, no part of the rule): 0.994 (0.009) over 91 sources, upper limit 1.012, median 0.997. The first study's 48 alone gave 0.993 (0.015), upper limit 1.023. Its near miss was imprecision, not a loss.
- **Today's default does not gain from long chains here**: 1.003 (0.008), against 0.928 (0.027) on the first study's sources. That gain came from a few sources with little noise, and these collections have fewer of them.

## (b) The components left out

`results/components.csv`, burn-in 250, 40 replicates (multiclass 20, forest fires 10 folds). RMSE of the quantity named, or the Brier score, as a ratio; coverage of 95% credible intervals, today -> candidate.

| component | setting | n | ratio | coverage of credible intervals |
|---|---|---|---|---|
| AFT, f | 60% censored | 500 / 2,000 | 0.834 (0.008) / 0.916 (0.007) | 0.987 -> 0.974 / 0.984 -> 0.976 |
| | 10% censored | 500 / 2,000 | 0.912 (0.010) / 0.943 (0.007) | 0.990 -> 0.975 / 0.982 -> 0.977 |
| heteroskedastic forest, f | heteroskedastic | 500 / 2,000 | 0.986 (0.010) / 0.978 (0.009) | 0.975 -> 0.965 / 0.975 -> 0.970 |
| the same, noise sd s(x) | heteroskedastic | 500 / 2,000 | 0.888 (0.016) / 0.755 (0.016) | 0.990 -> 0.947 / 0.978 -> 0.953 |
| heteroskedastic forest, f | Friedman, 300 predictors | 500 / 2,000 | 0.891 (0.009) / 0.963 (0.007) | 0.979 -> 0.965 / 0.978 -> 0.971 |
| BCF, individual effects | heterogeneous | 500 / 2,000 | 0.868 (0.026) / 0.923 (0.015) | 0.953 -> 0.957 / 0.960 -> 0.959 |
| | homogeneous | 500 / 2,000 | 1.08 (0.07) / 1.10 (0.06) | 0.995 -> 0.995 / 0.997 -> 0.996 |
| s-learner, individual effects | heterogeneous | 500 / 2,000 | **1.048** (0.016) / 1.02 (0.02) | 0.952 -> **0.921** / 0.967 -> 0.950 |
| | homogeneous | 500 / 2,000 | 0.697 (0.047) / 0.588 (0.045) | 0.996 -> 0.996 / 1.000 -> 0.993 |
| forest fires, variance forest, y | real data | 466 | 0.992 (0.006) | prediction intervals 0.903 -> 0.911 |
| random intercepts, f | 20 groups | 500 / 2,000 | 0.994 (0.008) / 0.987 (0.006) | 0.973 -> 0.959 / 0.974 -> 0.971 |
| linear part, f | linear + nonlinear | 500 / 2,000 | 0.949 (0.010) / 0.955 (0.007) | 0.986 -> 0.964 / 0.980 -> 0.975 |
| | linear | 500 / 2,000 | 0.723 (0.016) / 0.736 (0.020) | 0.997 -> 0.996 / 0.995 -> 0.996 |
| ordinal, probit link, probabilities | cumulative probit | 500 / 2,000 | **1.050** (0.008) / 1.000 (0.009) | 0.982 -> **0.916** / 0.985 -> 0.951 |
| ordinal, cloglog link, probabilities | cumulative cloglog | 500 / 2,000 | **1.03** (0.01) / 1.01 (0.01) | 0.976 -> **0.901** / 0.984 -> 0.945 |
| multiclass, `probit_independent`, Brier | 7 settings | 500 | 0.983 to 0.996 | 0.977 -> **0.829** (`mnp-corr-3`), 0.985 -> **0.839** (`sparse-26`), 0.934 to 0.996 in the other five |

**Bold**: a loss as the design defines it.

- **Multiclass**: over the settings the Brier score falls by 0.4 to 1.3% with every method, and the mean absolute error of the probabilities by 5 to 13%. Coverage falls most for `logit` in `sparse-26`, from 0.946 to 0.617.
- **With a wrong ordinal link** intervals cover too little already today (0.83 to 0.91), and the candidate makes that worse by 0.09 to 0.12.
- The interval of the variance between groups covers as today (0.80 and 0.78, against 0.83 and 0.78), so that open question has nothing to do with this prior.
- **Time**: mostly 1.5 to 3.4 times today's. BCF is not slower, as it has 200 trees already.

## (c) The individual causal effects

`results/causal.csv`, `results/causal_long.csv`, `results/extra.txt`. **The first study's numbers were for `sparse = TRUE`**, the default of its engine. With today's `sparse = FALSE` the loss is the same.
Coverage of the 95% intervals of the individual effects (300 fixed units, 100 data sets, SEs 0.001 to 0.012):

| setting | today | candidate | candidate + today's second splits | today's root, few second splits | 50 trees, alpha 0.3 | 200 trees, alpha 0.95 | sparse: today | sparse: candidate | candidate, k = 1 | BCF |
|---|---|---|---|---|---|---|---|---|---|---|
| `hill`, h = 0 (all effects equal) | 0.997 | 0.993 | 0.998 | 0.994 | 0.979 | 0.997 | 0.996 | 0.990 | 0.990 | 0.997 |
| `hill`, h = 1 (the study's) | 0.953 | **0.832** | 0.937 | 0.913 | 0.823 | 0.973 | 0.954 | 0.823 | 0.903 | 0.973 |
| `hill`, h = 2 | 0.938 | **0.839** | 0.916 | 0.894 | 0.851 | 0.948 | 0.950 | 0.863 | 0.897 | 0.958 |
| `targeted` | 0.969 | **0.887** | 0.966 | 0.947 | 0.852 | 0.986 | 0.968 | 0.888 | 0.928 | 0.979 |
| `binary` | 0.959 | **0.868** | 0.956 | 0.892 | 0.859 | 0.964 | 0.956 | 0.863 | 0.900 | |
| `hill`, h = 1, n = 2,000 | 0.950 | **0.912** | 0.965 | 0.952 | 0.888 | 0.984 | 0.954 | 0.921 | 0.909 | 0.962 |

Columns 4 and 5 are `m200_a30_deep` and `m200_shallow`.

**What it is.** A unit's effect can differ from the average only through trees that split on the treatment and on a covariate. That is 12.5% of today's trees and 1.2% of the candidate's before they see data, and the prior standard deviation of the
heterogeneity is 0.057 of the range of y against 0.017. The estimates are shrunk to the average, and the posterior is narrow as well, because it believes the prior. In `hill`, h = 1:

| | today | candidate |
|---|---|---|
| slope of the estimated on the true deviations from the average effect (1 = no shrinkage) | 0.58 (0.02) | 0.36 (0.02) |
| bias at a unit, root mean square | 0.246 | 0.359 |
| sampling standard deviation of the estimate | 0.271 | 0.197 |
| posterior standard deviation | 0.384 | 0.268 |
| coverage, third of the units with effects nearest to the average / farthest | 0.988 / 0.892 | 0.974 / 0.590 |
| coverage if each unit's bias is removed | 0.988 | 0.989 |
| RMSE of the effects, ratio | 1 | 1.128 (0.014) |

- **Bias and width both count.** The candidate's estimates with today's widths would cover 0.929, and today's estimates with the candidate's widths 0.856, against 0.951 and 0.818 (extra, normal approximation). So the narrower intervals are the larger
  part. They are not too narrow for the sampling variance, which they exceed, but they leave no room for the bias.
- **The explanations, against what they predicted:**
  1. *Too few interactions*: supported. No loss at h = 0, more shrinkage, the loss in the units far from the average, and most of it repaired by today's chance of a second split (86%, 77%, 96% and 96% at n = 500). `m200_shallow` loses too, but
     less than the candidate (27 to 74% of its loss, and nothing at n = 2,000), so few splits at the root matter as well. At n = 500 the coverage largely follows the prior standard deviation of the heterogeneity: 0.016 and 0.017 for the two arms
     with alpha = 0.3, 0.030 to 0.034 for the three in between, 0.057 with alpha = 0.95. **Against it**: the loss does not grow from h = 1 to h = 2 as predicted, since the data then show the heterogeneity (slope 0.60).
  2. *The number of trees*: rejected. 200 trees with alpha = 0.95 cover more than today, 50 trees with alpha = 0.3 as little as the candidate.
  3. *The sparse prior*: rejected. The loss is the same with and without it.
  4. *A shrunken average effect*: rejected as the cause. Its bias is small (-0.053 against -0.032 in `hill`, h = 1), and its intervals cover 0.94 to 0.99.
  5. *Slow mixing*: rejected. Long chains leave 0.874 against 0.871 on the same 20 data sets.
  6. *Too narrow without bias*: rejected as stated; see above.
- **The other side**: where all effects are equal the candidate's error is 0.58 (0.02) of today's. It is a prior belief in equal effects, good when true.

## Not run, and doubts

- **Not run**: long chains for the components of (b); the simulated families of the first study, whose results stand; any other candidate on real data.
- `m200_a30_deep` (200 trees, alpha = 0.3, beta = 0.337) keeps most of the coverage in (c). It was made to test an explanation and has seen no other data. It would need a study of its own.
- That few interactions also explain the lost coverage of the ordinal and multiclass probabilities is plausible (their functions have a product of two predictors, or many classes) but was not tested.
- The sources are what three benchmark collections contain. 12 of the 43 regression sources have fewer than 400 rows, and larger ones were cut to 3,000. Nothing here speaks about large data.
- A few small or odd sources make most of the regression SE: `visualizing_soil` is much worse at burn-in 250 and better with long chains. Without the largest and the smallest ratio the estimate is 0.995 (0.005) (extra).
- The covariates of (c) are few (5), and all but one matter. The size of the loss will differ elsewhere.
- Settings in (b) are many, and no correction for that was made. The coverage losses are about 5 SEs or more, so they do not depend on it; single small losses of accuracy may.

## How it was run

About 6.6 hours of one compute slot, with the timing runs (projected: 6 to 9; cap: 12), on a shared machine. The runs were paused at the user's wish and resumed; every unit is seeded and written when complete.

**Changes after the design was committed.** None to the rule, the sources, the arms, the folds or the replicates. `analyze_causal.R` and `analyze_components.R` were written while (c) ran and committed before any result was looked at. After the
results: `analyze_components.R` now treats the folds of the forest fires, which train on 465 or 466 rows, as one setting; `extra.R` was added and is marked as extra above.

---

*Everything from here to "Files" was written and committed (6c319cb5) before any fit on the new data.*

## Design, written before any result

"Today" is today's default (50 trees, alpha = 0.95); "the candidate" is 200 trees with alpha = 0.3, everything else at its default. Both have beta = 2 and k = 2. "Long" is a burn-in of 20,000.
Engine: 875387b5 (development of 2.4.0), in a private library. 4 chains, the default number of draws.

### (a) New real data

- **Sources.** Every data set of these named collections: PMLB's regression data sets, the OpenML suites 269 (AutoML benchmark, regression), 335 and 336 (Grinsztajn et al.'s tabular benchmark,
  regression), and for classification the two-class data sets of the suites 99 (OpenML-CC18), 334, 298 and 337 (Grinsztajn et al.). `sources.csv` lists all of them with the reason for each one left out:
  simulated, fewer than 100 or more than 250,000 rows (size of the download), more than 300 predictors, the rows of a source of the first study or of another candidate, or not readable (one, `colleges`). What is left is
  **43 regression and 32 classification sources** (`fetched.csv`: target, licence field, size).
- **Near-duplicates** were judged by hand from the names and descriptions (the tables in `make_sources.py`), and checked by `duplicates.R`, which looks for shared columns: it found none that the tables had missed.
  `522_pm10` and `547_no2` come from one Norwegian road study, with different responses; both are kept.
- **Licences.** PMLB is under the MIT licence; for OpenML, `fetched.csv` has the licence field ("Public" for most). The data are not kept in the repository.
- **Cleaning** as in the first study (`clean_external()`): at most 3,000 rows, drawn with a fixed seed; the rarer class is 1.
- **Folds.** 10 folds per source, fixed by a seed. Burn-in 250: all 10. Long: folds 1 to 5 for regression, 1 to 3 for classification.
- **Metrics**: test RMSE, or Brier score and log loss; coverage, width and interval score of the 95% prediction intervals; time.
- **Standard errors** are between sources, each source counting once with the mean over its folds.

**The rule** is the first study's. Compared with today's default at burn-in 250 on the same folds, both at burn-in 250 and with long chains:

1. regression: the upper 95% limit of the ratio of the test RMSEs (mean log ratio over the sources) is at most 1.02;
2. classification: the upper 95% limit of the paired difference in Brier score and in log loss, as a share of the constant prediction's score, is at most 0.01;
3. (added, as the first study asked for coverage in its simulations only, which are not repeated here) the 95% prediction intervals cover at least 0.93 on average over the regression sources, the first study's limit for a single cell.

Reported besides, without a verdict: medians, the worst sources, the number of sources worse or better by more than 5%, and the regression estimate over the old and new sources together.

### (b) The components left out

`components.R` runs `sim-aft`, `sim-heteroskedastic-forest`, `sim-bcf`, `bench-forestfires-hetero`, `sim-multiclass`, `sim-ordinal`, `sim-grouped` and `sim-linear-part` of `../../run_study.R` with their own seeds, with
today's default and with the candidate, at burn-in 250. 40 replicates of each, 20 of `sim-multiclass`; the forest fires have 10 folds. In `sim-bcf`, `bart_machine_bcf()` has 200 + 50 trees already, so the candidate only
changes the alpha of its first forest; the s-learner there is `bartMachine()` with the treatment as a predictor.

There was no rule for components. How they will be read: the candidate **loses accuracy** in a setting if the ratio of the main error (RMSE of f, of the effects or of the probabilities; Brier score) is above 1 by more than 2 SEs,
and **loses coverage** if the mean coverage of a 95% interval is below 0.93 and below today's by more than 2 SEs. With this many settings, one or two such findings are expected by chance, so the list is evidence and not a test.

**Cut**: long chains for these components (about 30 hours a replicate by the first study's estimate). Users run the burn-in of 250.

### (c) The individual causal effects

**Which prior the first study's numbers had.** Its engine (d6dc05c) had `sparse = TRUE` as the default of `bart_machine_causal()`; `sparse = FALSE` came later (5aaf5771). So "today" is measured again here.

`causal_coverage.R` uses the data of `sim-causal` (n = 500; `hill`, `targeted`, `binary`), with the heterogeneity of the effect scaled by h: tau(x) = 1.5 + h (0.5 x2 + x5 - 0.5), where h = 1 is the study's effect.
Settings: `hill` with h = 0, 1 and 2, `targeted` and `binary` with h = 1, and `hill` with h = 1 and n = 2,000. 100 data sets each. The effects are estimated at 300 fixed new units, the same in every data set, so that
the error at each unit splits into bias and sampling variance, and the effect into its average and each unit's deviation from it. Each arm differs from its neighbours in one thing:

| arm | trees | P(root splits) | P(child splits) | else |
|---|---|---|---|---|
| `base` (today) | 50 | 0.95 | 0.24 | `sparse = FALSE` |
| `m50_a30` | 50 | 0.3 | 0.075 | |
| `m200` | 200 | 0.95 | 0.24 | |
| `m200_a30` (the candidate) | 200 | 0.3 | 0.075 | |
| `m200_a30_deep` | 200 | 0.3 | 0.24 (beta = 0.337) | |
| `m200_shallow` | 200 | 0.95 | 0.075 (beta = 3.663) | |
| `base_sparse`, `m200_a30_sparse` | | | | `sparse = TRUE` |
| `m200_a30_k1` | 200 | 0.3 | 0.075 | k = 1, leaves twice as wide a priori |
| `bcf` | 200 + 50 | | | `method = "bcf"`, a reference |

`base` and the candidate also with long chains (`hill`, h = 1, 20 data sets).

**Explanations and what each predicts:**

1. *Too few interactions.* An individual effect differs from the average only through trees that split on the treatment and on a covariate, which needs two splits in a row. By draws from the prior alone
   (`prior_heterogeneity.R`, `results/prior_heterogeneity.csv`), 12.5% of today's trees do that and 1.2% of the candidate's, and the prior standard deviation of the heterogeneity is 0.057 of the range of y against 0.017.
   Predicts: no loss at h = 0, more loss the larger h, estimated deviations shrunk to 0, and the largest loss where the true effect is far from the average; `m200_shallow` loses as well; `m200_a30_deep` repairs most of it.
   **Against it** would be: a loss at h = 0, full coverage of `m200_shallow`, or no repair by `m200_a30_deep`.
2. *The number of trees*: `m200` loses, `m50_a30` does not.
3. *The sparse prior*: the loss is there only with `sparse = TRUE`.
4. *The average effect is shrunk* (its prior is half as wide as well): bias of the average effect; the deviations are covered.
5. *Slow mixing*: long chains repair it.
6. *Intervals too narrow without bias*: the posterior standard deviation is smaller than the sampling standard deviation, while the bias is small.

### Time, projected before the runs

From a timing run (one replicate of (b); one data set of (c) with replicate number 901, which the study does not use) and the first study's times, on one slot (6 processes): (c) 1.4 hours, (a) regression 2.1, (a) classification
1.0, (b) 1.7 (of which multiclass 0.8); about 6 hours, up to 9 if the machine is shared, against a cap of 12. Order: (c), (a) regression, (a) classification, (b).
Only run times were looked at, except five numbers of today's default in the timing run of `sim-bcf`, printed by accident. That replicate (number 1) is part of the study.

## Files

`make_sources.py`, `sources.csv`: the sources. `fetch_new.R`, `fetched.csv`, `duplicates.R`: the downloads and the search for duplicates. `confirm_real.R`, `analyze_real.R`: (a). `components.R`, `component_driver.R`: (b).
`analyze_components.R`: its table. `causal_coverage.R`, `prior_heterogeneity.R`, `analyze_causal.R`: (c). `extra.R`: what was added after the results. The long scripts run through `../run_chunks.sh`.
