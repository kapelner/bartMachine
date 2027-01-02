# How often the checks of predictions reject (2.4.0)

`level_and_power.R` fits right and wrong models to 60 simulated data sets of 300 records (3 predictors, 50 trees, one chain, 5 folds) and counts how often `check_calibration()`,
`check_posterior_predictive()`, `check_systematic_error_regions()` and `check_survival_predictions()` give p < 0.05; `level_and_power.csv` has every result. With 60 data sets a true 5% gives 0 to 12%.

- **Right models** (regression, classification, Poisson, negative binomial, survival): the tests of calibration reject 0-7%, those of survival by risk group 0-2%, the posterior predictive
  checks 0-10% in sample and 0-15% out of fold (the skewness of Poisson counts; else at most 5%). The smallest p-value of the error regions is below 0.05 in 0% (regression, Poisson), 10% (negative
  binomial) and 13% (classification): the test by random signs assumes symmetric errors, and BART also shrinks probabilities, which this study does not separate.
- **Wrong models**: exponential errors are found by the skewness and the omnibus test in 100%, overdispersed counts by the spread in 100% and by the share of zeros in 98-100%. Noise that grows with a predictor is found by
  the spread in 82% and by the omnibus test in 42%, as calibration is an average over the records.
- **In sample or out of fold** makes little difference for the posterior predictive checks (e.g. the maximum with exponential errors: 73% and 70%), so the cheaper one is the default.
- A model without a useful predictor is calibrated, only less sharp: no check of its own predictors finds it (`search_in` of `check_systematic_error_regions()` looks in other variables).

## Coverage by the size of the prediction

`coverage_by_prediction.R` counts how often the test `coverage` of `check_calibration()` rejects: whether the 90% prediction intervals hold equally in four groups by the size of the held-out prediction. 400 data sets per
situation, 300 records unless something else is said. The rule was fixed before the first fit (`git show aa18dd1d`): with right models at most 8% at 5% (5% plus 2.75 standard errors), and at least 80% and more than `spread` when the noise grows with the mean.

| Situation | rejected at 5% | at 1% | `spread` at 5% | coverage of the 90% intervals by quarter | first version of the test, at 5% |
|---|---|---|---|---|---|
| constant noise, right | 5.5% | 0.2% | 0.2% | 0.89, 0.89, 0.90, 0.90 | 3.8% |
| constant noise, right, n = 100 | 3.2% | 1.0% | 0.2% | 0.88, 0.89, 0.89, 0.89 | 7.5% |
| constant noise, right, 300 new records | 4.5% | 0.8% | 18.2% | 0.89, 0.89, 0.89, 0.90 | 11.8% |
| varying noise, right | 4.5% | 1.0% | 0.0% | 0.92, 0.89, 0.89, 0.89 | 4.0% |
| log response, right | 5.5% | 0.2% | 0.2% | 0.89, 0.89, 0.90, 0.90 | 3.8% |
| nonparametric errors, exponential errors | 4.2% | 0.8% | 0.0% | 0.93, 0.93, 0.93, 0.93 | 11.5% |
| right-censored, right | 6.2% | 0.8% | 0.5% | 0.90, 0.89, 0.90, 0.89 | 6.0% |
| Poisson, right | 4.5% | 1.0% | 8.8% | 0.91, 0.91, 0.91, 0.91 | 3.2% |
| negative binomial, right | 6.8% | 0.8% | 0.2% | 0.90, 0.90, 0.90, 0.90 | 4.5% |
| hurdle, right | 5.0% | 1.5% | 0.2% | 0.89, 0.89, 0.90, 0.91 | 4.2% |
| noise grows with the mean, constant in the model | 93.8% | 75.2% | 3.2% | 0.98, 0.93, 0.88, 0.80 | 85.0% |
| the same, n = 100 | 25.2% | 8.2% | 0.5% | 0.96, 0.92, 0.87, 0.81 | 23.8% |

- **The first version failed.** It compared the shares with the level (chi^2 with a degree of freedom per group; `coverage_by_prediction_first_test.csv`, seeds from 5001) and rejected right models in 11.8% of the data sets on new records, where an
  error of the estimated sigma moves all shares together, and in 11.5% with exponential errors, whose intervals are too wide everywhere. The test that is in the package compares the groups with each other.
  It was judged by the same rule with other seeds (from 200001; `coverage_by_prediction.csv`).
- **Level:** 3.2 to 6.8% in the ten situations with right models, at 1% 0.2 to 1.5%. The rule is met.
- **Power:** 93.8% for a noise whose sd grows with the mean from 0.5 to 2.5, where `spread` finds 3.2%. With 100 records only 25%: look at the shares and their intervals too.
- The intervals of a heteroskedastic model cover a little more than 90% for the smallest predictions (0.92).

## The tests on new data

With `new_data` one model predicts all records, so what it has wrong (its mean, its noise) is shared by them. The tests of `check_calibration()` took the records as independent: with about as many new as training records the variance of such a
statistic is twice what they assumed, and a test at 5% rejects in 2 P(Z > 1.96 / sqrt(2)) = 17%. `coverage_by_prediction.R` found 18.2% for `spread`.

`new_data_level.R` counts how often `location`, `spread`, `skewness` and `omnibus` reject (classification: `location` and `spread` of every level), 400 data sets per situation: 16 with right models (all kinds, 20 to 3000 new and 100 to 1000 training
records) and 4 with wrong ones. **The rule, fixed before the first run of this script:**

- Right models: each test rejects at most 9% at 5% in every situation (5% plus 3.7 standard errors, as there are some 60 numbers), and at most 6.5% on average over the situations. A test may reject too rarely, which is reported.
- Wrong models: at least 80% for exponential errors (`skewness`), overdispersed counts (`spread`), new responses that are 0.4 standard deviations of the noise too high (`location`) and a noise of the new data 1.4 times as large (`spread`).
- A version that fails is reported, and the next one is judged with other seeds.
