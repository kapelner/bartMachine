# `check_calibration()` by the size of the prediction

## Design (2027-01-02)

A check that is passed is an average over the records: the houses of the agent trial (noise grows with the price), modelled with constant noise, have p = 0.52 for `spread`, and the 90% intervals hold for 90% of all prices and 76% of the
dearest quarter. `check_calibration()` now shows this itself, for every model with a predictive distribution (constant and varying noise, log response, nonparametric errors, censored, counts, hurdle).

- **Where the numbers come from.** The PITs u that the check has already, and the held-out predictions (the mean; counts: with the exposure; hurdle: the mean of both parts). A response is in its central interval of level L if |2u - 1| <= L, as in
  the table `coverage`. So nothing is fitted again, and discrete and censored responses get the treatment of the other tests: u is drawn between the two values of the distribution function, and is uniform under the right model whatever the
  prediction. For such a response "inside" is therefore decided in part by chance (with the seed), which costs power but not validity.
- **Groups.** `num_groups` = 4 groups of about equal size by ascending prediction (`score_groups()`, as the risk groups of `check_survival_predictions()`); equal predictions are not separated. The prediction does not depend on the response that is checked, as that
  is held out, so within a group the responses inside are binomial(n_g, L) for the right distributions.
- **Level.** A new argument, `coverage_level` = 0.9. `conf_level` is another thing: the level of the confidence intervals of what is shown (Wilson's, as for the other shares). 0.9 rather than 0.95, because a group of 50 to 100 rows has only 2 to 5 rows
  outside 95% intervals.
- **Test.** A fifth row of the table, `coverage`: Pearson's chi^2 test that the shares are equal in all groups (degrees of freedom: groups - 1). The level of the intervals on the whole is what `spread` tests.
  The first version compared the shares with the level, X^2 = sum (inside - n_g L)^2 / (n_g L (1 - L)) with a degree of freedom per group. It failed the rule below and was replaced before the
  second simulation: see "Results". By simulation with 4 binomial groups and L = 0.9 the test of equality has the level 0.03 to 0.05 at 5% from 20 rows per group on.
- **Result.** A table `coverage_by_prediction` with `from`, `to` (the smallest and largest prediction; of a log response exp of it, the predicted median, in the unit of the response), `n`, `coverage`, `lower`, `upper`, and the number `coverage_level`. Existing rows, names, values and
  their order do not change. The text has the table below the tests.
- **Not done: grouping by a column.** It would need one more argument with a column of numbers or texts in 14 languages and three servers, and `check_systematic_error_regions()` looks at the columns. The PITs are there for each record, so it is one line:
  in R `tapply(abs(2 * attr(check, "pit") - 1) <= 0.9, X$neighborhood, mean)`.
- **Classification** has its groups by predicted probability already, and stays as it is.

### The rule for judging, fixed before any model was fitted

`calibration/model_diagnostics/coverage_by_prediction.R`: 300 records, 3 predictors, 50 trees, one chain, 5 folds, as in `level_and_power.R`; 400 data sets per situation.
1. *Level.* With the right model (constant noise; varying noise with `heteroskedastic = TRUE`; log response; nonparametric errors with exponential errors; right-censored; Poisson; negative binomial; hurdle; constant noise with 100 records; and constant noise with 300 new records), the test rejects at most 8% of the
   data sets at 5% (5% plus 2.75 standard errors). Less than 5% is accepted and reported.
2. *Power.* With a noise that grows with the mean (sd from 0.5 to 2.5) and constant noise in the model, it rejects at least 80%, and more often than `spread`.
3. If a part fails, the test is changed and judged again with other seeds; the failure is reported.

### Results

*First run* (seeds 5001-5400; the comparison with the level): constant noise 3.8%, with 100 records 7.5%, **with 300 new records 11.7%: failed** (limit 8%; `spread`, which was there before, rejects 16.8% there). An error of the estimated
sigma moves the coverage of all new records together; out of fold it cancels between the folds. *Changed, before any other result was used:* the test compares the groups with each other only, where that error cancels. It is judged by the same rule in a second run with the seeds 200001-200400.

*Second run* (the test that compares the groups): passed. Level 3.3 to 6.8% in the ten situations with right models (limit 8%; 4.5% on new records), power 93.8% (at least 80%, and more than `spread`, 3.3%). With 100 records the power is 25%.
All numbers: `calibration/model_diagnostics/README.md`.

## NEWS: New functions and options
* `check_calibration()` of regression, count and hurdle models also shows whether the prediction intervals hold for small and for large predictions: the share of the responses in the 90% intervals (`coverage_level`) in 4 groups
  (`num_groups`) by the size of the held-out prediction, with an interval of its own (attribute `"coverage_by_prediction"`, printed below the tests, and a third panel of the plot), and a test, `coverage`, of whether that share differs
  between the groups. A model with constant noise can pass the other tests while its intervals are too wide for small and too narrow for large predictions. The other tests and numbers are as before. In all 14 languages and the
  three MCP servers.

## FINISHED: Model diagnostics
- [x] **`check_calibration()` by the size of the prediction** (2027-01-02, branch `calibration-coverage`): see the design above, and `calibration/model_diagnostics/` for its level and power. One function of the engine, `coverage_by_prediction()` in `bart_checks.h`; nothing is fitted again.
      Right models are rejected in 3.3 to 6.8% of 400 data sets each at 5% (constant and varying noise, log response, nonparametric errors, censored, Poisson, negative binomial, hurdle, 100 records, new data); a noise that grows with the mean is
      found in 93.8%, where `spread` finds 3.3%. A first version, which compared the shares with the level, failed the rule fixed beforehand (11.8% on new data) and was replaced. Houses of the agent trial: constant noise, 0.94, 0.92, 0.87, 0.74 by quarter,
      p = 7e-7 (`spread` p = 0.33); varying noise, 0.84, 0.90, 0.91, 0.81, p = 0.045.

## ROADMAP
- The undecided item on the coverage by quarters of the prediction (`changes/agent-trial-fixes.md`) is done and was removed there.
