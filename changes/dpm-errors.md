# Nonparametric errors: a Dirichlet-process mixture (DPMBART)

## NEWS: New options
* `bartMachine(..., nonparametric_errors = TRUE)`: the errors of a regression are a Dirichlet-process mixture of normals instead of normal (DPMBART, George et al. 2019), so
  they may be skewed, have several modes or heavy tails; `error_prior` changes the prior, whose defaults are the paper's. Predictions are E(y | x), prediction intervals the
  quantiles of the mixture. `get_error_density()` gives the estimated density of the errors with its credible intervals and the number of clusters in every draw. It can be
  combined with `linear_covariates`; other additions to the sampler are refused. Such models are saved as a kind of their own (38). See "Nonparametric errors" in `?bartMachine`.

## ROADMAP
- Remove "DPMBART-style errors" from "Quantile BART and nonparametric errors" (2.4.0), and add there:
- [ ] `bartMachine (nonparametric_errors)` and `get_error_density` for every language (`missing` in `bindings/parity.csv`): the option with `error_prior`, reading the files
      of kind 38 (which every package refuses now with a message), the intervals (`response_intervals` in `bart_augment.h`) and the MCP servers. (2.4.0)
