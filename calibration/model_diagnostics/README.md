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
