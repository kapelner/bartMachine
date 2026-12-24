# summary() and glance(): the R-hat of f(x), and the held-out error

## NEWS: Changes that break code
* **`rhat` of `summary()`, `print()` and `generics::glance()` has a new meaning**: the largest split R-hat of f(x) at 50 evenly spaced training rows, those that
  `bart_machine_convergence_diagnostics()` checks by default, and `rhat_of` is `"f(x)"`. It was the R-hat of sigma^2 (`"sigsq"`) or, for classification, of the number of leaves
  (`"num leaves"`). Code that reads `rhat` gets other numbers. sigma^2 drifts for 10,000 and more iterations, and the chains then reach a posterior that can predict worse, so its
  R-hat is large and does not say what to do. `rhat` is `NA`, and the printed line says why, for a model loaded from a file, with `linear_covariates` or `random_intercepts`, and
  with fewer than 4 draws per chain. `plot_convergence_diagnostics()` still shows the R-hat of sigma^2.
* `summary()` and `print()` no longer say only that "the chains disagree" when R-hat is above 1.01, and `bart_machine_convergence_diagnostics()` no longer advises a longer burn-in: they
  point to the error on held-out data.

## NEWS: Other
* `summary(model, new_data = , new_y = )` and `print()` with these arguments give the errors at test data: the RMSE and the coverage of the 95% prediction intervals for regression, both on the
  scale of the response also for `response_transform = "log"`; the misclassification error and the Brier score for classification, multiclass and ordinal models. The list has them as
  `held_out_n`, `held_out_rmse`, `held_out_coverage`, `held_out_misclassification_error` and `held_out_brier_score`. A model with a censored response gives an error, and its R-hat line
  and `bart_machine_convergence_diagnostics()` (new element `censored`) do not point to the held-out error, as `k_fold_cv()` refuses such models too. With `linear_covariates`,
  `random_intercepts` or `heteroskedastic`, which `k_fold_cv()` refuses, they name test data only (new element `k_fold_cv` of the diagnostics). Without test data one line says how
  to get them.

## FINISHED: Convergence and defaults
- [x] **The R-hat line of `summary()` / `print()` uses f(x) instead of sigma^2, and held-out error is reported.** One computation (`diagnose_f()` in R, `internal::f_at_rows()` in C++) serves
      the summary and `bart_machine_convergence_diagnostics()`, so their numbers are identical. In C++ `fit()` keeps the 50 rows (not in the model file), so all 13 languages give R's
      number without the training data. New in the C interface: `bart_held_out_errors()`, `bart_extended_held_out_errors()`, `bart_multiclass_held_out_errors()`,
      `bart_summary_with_held_out()`. The time of `summary()` with 200 trees, 1,000 draws and 4 cores: 0.17 s at
      n = 10,000 and 0.14 s at n = 100,000 (before 0.002 to 0.003 s; the fits took 3 and 45 to 77 s): it depends on the trees and draws, not on n.
      Tests: `test-summary-held-out.R`; `bindings/reference/checks/` (lines `errors...`) and `summary_held_out.txt`, compared with `==` by `cpp_tests/test_checks.py` and by every
      language.

## ROADMAP
- Remove "The R-hat line of `summary()` / `print()` uses f(x) instead of sigma^2 ...": done.
- After the merge of `convergence-additions` and `convergence-languages`: `summary()` can give the R-hat of f(x) also with a linear part or random intercepts. In R,
  `diagnose_f()` takes `training_data(bart_machine)[rows, ]` in place of `bart_machine$X[rows, ]`, and `no_f_at_training_rows()` loses its second case. In C++, `fit_extended` keeps the
  rows of the whole table, and `ModelAssembly::rhat_of_f()` uses the f(x) of the whole model that `ExtendedModel::convergence_diagnostics()` has. Then the reference files again.
