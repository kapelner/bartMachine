# The log-linear models in every language

## NEWS: Other
* Counts (`bart_machine_count()`, Poisson and negative binomial, with exposures) and multinomial logistic classification (`multiclass_method = "logit"`) are in the C and C++ interfaces, the packages
  for the 13 other languages (`bart_machine_count` in each language's case style; `CountModel` or `predict_count` for the expected counts, the prediction intervals of new counts and the
  probability of a zero) and the MCP servers (`fit_count`). For the same data, options and seed they give R's numbers bit for bit, and they read and write R's model files. (Then drop "in R only so far" from the bullets on counts and on multinomial logistic
  classification.)

## ROADMAP
- Remove "The log-linear models in every language" (2.4.0).
