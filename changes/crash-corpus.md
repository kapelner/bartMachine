# The crash corpus, and the bugs it found

## NEWS: Corrections
* Predictions for new data were wrong, without a warning, if two columns of the model matrix had the same name: a numeric predictor `g_a` next to a factor `g` with a level `a`, two
  factors whose dummies get the same name, or two columns of `X` with the same name. Both columns got the values of the first. The fit itself and its in-sample statistics were right. In all languages.
* `predict()` and the other functions that take `new_data` refuse new data that lack a predictor. They took its values as 0, without a warning.
* `predict()` refuses a missing or infinite value of a `linear_covariates` column. It returned `NA` without a warning.
* `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_count()`, `bart_machine_hurdle()` and `bart_machine_causal()`: a factor level in new data that
  training did not have is ignored with a warning, as `predict.bartMachine()` does. It was an error about missing values, or was taken as a missing value with `use_missing_data = TRUE`.
* A model with a matrix as a column of `X` can be read again after `bart_machine_save()`, and can be exported.
* `summary()` and `print()` work if the tests of the residuals cannot be done (fewer than 3 rows, or residuals that are all the same): their p-values are `NA`.
* `calc_prediction_intervals()` of a model with `nonparametric_errors = TRUE` never ended if the range of the response was below about 1e-162. In all languages.
* `bart_machine_bcf()` refuses a covariate named `propensity`, the name of the column it adds, and says so if a factor has `NA` as a level.
* `bart_machine_save()` of a model with `missing_indicators = TRUE` but without `use_missing_data = TRUE` writes the same bytes as the other languages do (the predictions were the same before).
* Ruby: `linear_covariates` may be a single name, as in R. It was a `NoMethodError`.
* Erlang: `infinity` and `neg_infinity` are numbers in a column of a table (a column with them was refused), and a column in which every value is missing is a column
  of numbers in training data, and what it was in training in new data, for every kind of model (`bart_machine_extended/3` and `bart_machine_ordinal/4` refused it).

## FINISHED: Tests
- [x] **The crash corpus** (`scripts/crash_corpus/`, `.github/workflows/crash-corpus.yml`): 26 kinds of model on 68 awkward data sets, generated and real, with every pair of 18 options, weekly. Its
      first full run (53032123981, 1,768 cases) found the bugs of `R/tests/testthat/test-crash-corpus.R`.
- [x] **The crash corpus of the other languages** (`scripts/crash_corpus/languages/`, `.github/workflows/crash-corpus-languages.yml`): 24 kinds of model on 60 of the data sets in every language,
      whose numbers and saved models must be R's to the last bit.
