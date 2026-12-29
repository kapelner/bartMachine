# 200 trees with alpha = 0.3: new data, the components left out, and the individual causal effects (2026-12-29)

`../README.md` found 200 trees with alpha = 0.3 the closest candidate for another default prior, but it failed the rule on real regression. Before any change
of the default it asked for (a) a confirmation on real data it had not used, (b) the model components it had left out, and (c) an explanation of the low
coverage of the individual causal effects. This is that study. It changes no default and no engine code.

**Results: not yet available.** Everything below was written and committed before any fit on the new data.

---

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
`causal_coverage.R`, `prior_heterogeneity.R`: (c). The long scripts run through `../run_chunks.sh`.
