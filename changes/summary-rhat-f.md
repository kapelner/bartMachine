# summary(), print() and glance(): the R-hat of f(x), and the held-out error

The integration step corrects three bullets of NEWS.md's section 2.3.0, which describe things that are themselves new in 2.3.0 and unreleased. There is no entry under
"Changes that break code": the list of `summary()` and `glance()` are in no release, so `rhat` changes for nobody. Only the printed line differs from 2.2.0.
- "Changes that break code", the bullet "`summary()` of a `bartMachine` model returns, invisibly, a list ...": its last sentence, "The printed text is unchanged.", becomes
  "The printed text changes only in its line of R-hat and a last line on held-out errors (see Other)."
- "New functions", the bullet "`tidy()` and `glance()` ...": its end, "one row with the model's size, in-sample fit and R-hat", becomes "one row with the model's size,
  in-sample fit and largest R-hat of f(x)".
- "Changes in results", the bullet "Why sigma^2 falls with a longer burn-in ...": add "`summary()` and `bart_machine_convergence_diagnostics()` no longer point to a longer burn-in (see Other)."

The bullet of version 1.4.5 ("`summary()` and `print()` show the R-hat of σ² (of the number of leaves for classification)") is the history of that version and stays.

## NEWS: Other
* The R-hat that `summary()` and `print()` show is the largest split R-hat of f(x) at 50 evenly spaced training rows, those that `bart_machine_convergence_diagnostics()` checks by
  default, and f(x) includes `linear_covariates` and `random_intercepts`. It was that of sigma^2 or, for classification, of the number of leaves. sigma^2 drifts for 10,000 and more
  iterations, and the chains then reach a posterior that can predict better or worse, so its R-hat is large and does not say what to do. `rhat` of the list that `summary()` returns and
  of `glance()` is this number. It is `NA`, and the printed line says why, for a model loaded from a file and with fewer than 4 draws per chain.
  `plot_convergence_diagnostics()` still shows the R-hat of sigma^2.
* Where R-hat is above 1.01, which is common for BART, `summary()` and `bart_machine_convergence_diagnostics()` no longer say only that the chains disagree or advise a longer
  burn-in, but point to the error on held-out data, by which to compare settings.
* `summary(model, new_data = , new_y = )` and `print()` with these arguments give the errors at test data: the RMSE and the coverage of the 95% prediction intervals for regression, both on the
  scale of the response also for `response_transform = "log"`; the misclassification error and the Brier score for classification, multiclass and ordinal models. The list has them as
  `held_out_n`, `held_out_rmse`, `held_out_coverage`, `held_out_misclassification_error` and `held_out_brier_score`. Without test data one line says how to get them. A model with a
  censored response has no such errors.

## FINISHED: Convergence and defaults
- [x] **The R-hat line of `summary()` / `print()` uses f(x) instead of sigma^2, and held-out error is reported.** One computation (`diagnose_f()` in R, `internal::f_at_rows()` in C++) serves
      the summary and `bart_machine_convergence_diagnostics()`, so their numbers are identical, also with a linear part or random intercepts (`training_data()` in R; in C++
      `summary_with_f()` gets the f(x) of the whole `ExtendedModel`). In C++ `fit()` keeps the 50 rows (not in the model file), so all 13 languages give R's
      number without the training data. New in the C interface: `bart_held_out_errors()`, `bart_extended_held_out_errors()`, `bart_multiclass_held_out_errors()`,
      `bart_summary_with_held_out()`. The texts name `k_fold_cv()` only for models that it takes, and no held-out error for a censored response (new elements `k_fold_cv` and
      `censored` of the diagnostics). The MCP servers' `convergence_diagnostics` gives the same advice. The time of `summary()` with 200 trees, 1,000 draws and 4 cores: 0.17 s at
      n = 10,000 and 0.14 s at n = 100,000 (before 0.002 to 0.003 s; the fits took 3 and 45 to 77 s): it depends on the trees and draws, not on n.
      Tests: `test-summary-held-out.R`; `bindings/reference/checks/` (lines `errors...`) and `summary_held_out.txt`, compared with `==` by `cpp_tests/test_checks.py` and by every
      language.

## ROADMAP
- Remove "The R-hat line of `summary()` / `print()` uses f(x) instead of sigma^2 ...": done.
