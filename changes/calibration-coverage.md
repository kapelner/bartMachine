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
- **Test.** A fifth row of the table, `coverage`: Pearson's X^2 = sum over the groups of (inside - n_g L)^2 / (n_g L (1 - L)), chi^2 with as many degrees of freedom as groups: it is large if the shares differ from each other or all from L. Calculated exactly for
  4 binomial groups with L = 0.9, chi^2 has the level 0.047 to 0.054 at 5% from 20 rows per group on (0.065 with 10), and 0.011 to 0.018 at 1%.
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
