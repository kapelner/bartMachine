# The log-linear models in every language

## NEWS: Other
* Counts (`bart_machine_count()`, Poisson and negative binomial, with exposures) and multinomial logistic classification (`multiclass_method = "logit"`) are in the C and C++ interfaces, the packages
  for the 13 other languages (`bart_machine_count` in each language's case style; `CountModel` or `predict_count` for the expected counts, the prediction intervals of new counts and the
  probability of a zero) and the MCP servers (`fit_count`). For the same data, options and seed they give R's numbers bit for bit, and they read and write R's model files. (Then drop "in R only so far" from the bullets on counts and on multinomial logistic
  classification.)

## FINISHED: 2.4.0
- [x] The log-linear models in every language: `bart_machine_count` (kind 15) and `multiclass_method = "logit"` (kind 23), compared with `bindings/reference/log_linear/` (`make_log_linear_reference.R`) by a test in every package. Together with a quantile or
      nonparametric errors they are refused, as in R, and their default `k` is 2 (`cpp_tests/test_combinations.py`, `python/tests/test_combinations.py`). Tested with the other two: see "Quantile BART in every language".

## ROADMAP
- Remove "The log-linear models in every language" (2.4.0).
