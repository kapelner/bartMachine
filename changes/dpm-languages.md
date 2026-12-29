# Nonparametric errors in every language and in the MCP servers

## NEWS: Other
* Nonparametric errors (`nonparametric_errors = TRUE` with `error_prior`, and `get_error_density()`) are in all 13 language packages and in the C and C++ interfaces, with R's numbers and R's model file; the MCP servers
  have them as options of `fit_model` and as the tool `error_density`. (Then drop "and in R only so far" from the bullet on nonparametric errors.)

## FINISHED: Quantile BART, nonparametric errors, log-linear models and soft splits
- [x] Nonparametric errors in every language: `bartMachine (nonparametric_errors)` with `error_prior`, and `get_error_density`. C: `nonparametric_errors` and `error_prior_nu`, ..., `error_prior_concentration` (NaN: not given) at the end of
      `bart_options`, `bart_extended_has_nonparametric_errors()`, `bart_extended_error_density()`, `BART_KIND_NONPARAMETRIC_ERRORS`; C++: `FitOptions::nonparametric_errors` and `error_prior`, `ExtendedModel::error_density()`. Such a model is
      an `ExtendedModel` in every language. Its intervals are `response_intervals()`; what R refuses is refused, in R's words (a bad part is `error_prior: nu` where R says `error_prior$nu`). Reference: `bindings/reference/dpm/` (four models of `make_dpm_reference.R`), compared with `==` (the p-value of R's own t-test to 1e-9), the files' bytes
      included, by `cpp_tests/test_nonparametric_errors.py` and a test in each package. Stata installs at most 100 files of a package, and `stata/bartmachine.pkg` now names 98 (with the
      licences file that the release adds and the user's plugin, 100): a further command needs a file less.
      The references hold no number of cores, which is 1 without OpenMP. Tested with the other two: see "Quantile BART in every language".

## ROADMAP
- Tick "Nonparametric errors in every language" under 2.4.0.
