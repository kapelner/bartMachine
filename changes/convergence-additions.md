# The functions that predict at the training rows work for models with a linear part or random intercepts, in every language

## NEWS: Corrections
* None: `linear_covariates` and `random_intercepts` are new in 2.3.0, so no release had the fault.

## FINISHED: Additions to the sampler
- [x] **`bart_machine_convergence_diagnostics()` for models with `linear_covariates` or `random_intercepts`**: it predicted at `bart_machine$X`, which lacks these columns, and
      stopped unless `num_rows = 0`. So did `plot_y_vs_yhat()` with intervals at the training data and `get_projection_weights(regression_kludge = TRUE)`. Such a model now
      keeps the columns (`X_additions`, only then), and the private `training_data()` puts them back. Models built before the fix have to be rebuilt.
      Tests: `test-sampler-additions.R`, for a linear part, random intercepts, both, and classification.
- [x] **The same diagnostics in the 13 languages and the MCP servers**: the languages had them only of the trees of an `ExtendedModel`. Compared with R at 50 rows, these gave
      R's numbers and text for censored and heteroskedastic models, and R's numbers for a plain model of log(y), whose text named the wrong scale. They differed at every row with a linear part or
      random intercepts (R-hat by up to 0.70 on the reference data). For ordinal models they named the probit scale, and R-hat moved at 5 of 51 quantities even with no other part (ties lost by
      the way through probabilities). `bart::ExtendedModel::convergence_diagnostics()` and `bart_extended_convergence_diagnostics()` now take f(x) of the whole model as R defines it, and
      `bart_convergence_text()` names its scale (a new result `log_response`). `bart_machine_convergence_diagnostics()` is a method of the extended model in all 13 languages.
      Reference: `bindings/reference/extended/convergence.txt` and `convergence_messages.txt`, by R (`make_convergence_reference.R`): 16 cases. `cpp_tests/test_extended.py` compares all of
      them with `==` and the texts byte for byte, and each language's tests compare 13 of them. The three MCP servers no longer refuse these models; `mcp/test_same_answers.py`
      compares their answers, now also the R-hat of ordinal models, which it had to leave out before.

## ROADMAP
- Remove "`bart_machine_convergence_diagnostics()` fails for models with `linear_covariates` or `random_intercepts`": done in R, in the 13 languages and in the MCP servers.
