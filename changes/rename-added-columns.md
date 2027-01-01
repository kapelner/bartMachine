# Covariates named like a column that the model adds; causal forests impute missing covariates

## NEWS: New options
* `bart_machine_bcf()` takes missing values of the covariates: with the new argument `impute = TRUE` (the default) each covariate that has some is predicted from the other covariates, never from the
  treatment or the response, by a `bartMachine()` model of its own, also in new data. With `impute = FALSE` they are an error, as before. In all languages.

## NEWS: Other
* A numeric covariate with the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, and `propensity` of `bart_machine_bcf()`) is no longer an error:
  it is called `x_<name>` in the trees and variable importances, with a warning. The data, also new data, keep the name. In all languages.
