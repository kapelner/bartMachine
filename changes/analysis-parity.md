# Two differences between R and the other languages in the analysis functions

## NEWS: Corrections
* `cov_importance_test()` of a binary classification with more than 1,000 rows: R rounded the misclassification errors to 3 digits before it compared them, so that errors that differ counted as equal and the
  p-value could be too large. They are compared, and returned, as they are now, as in the other languages. Seeded p-values can change for such data only.
* `check_extrapolation()` of a model whose trees have no splits weighs all predictors alike in all languages, as in R. It was an error in the others.
