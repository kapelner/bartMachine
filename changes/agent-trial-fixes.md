# What misled four agents who did not know bartMachine

## NEWS: Corrections
* The MCP server in R (`mcp_serve()`) reads the arguments of a call by their exact names. It took `times` of `check_survival_predictions` for `time` and refused the call. `predict` with `output_csv_path` now also
  writes the curves of survival models and censored regressions to the file, as the servers in Python and JavaScript do; it was ignored. All three return the average curves beside the file.
* Help: the probabilities of `k_fold_cv()` are in `phat` (not `p_hat`), `L2_err` is the L2 error, and what it refuses is listed; `bart_machine_convergence_diagnostics()` said that `k_fold_cv()` refuses heteroskedastic models, which it does not.
* Help of `var_selection_by_permute()`, `investigate_var_importance()` and `cov_importance_test()`, in all languages: which question each answers, and that a variable that is not selected can matter, above all beside a few strong predictors.
* Help of `summary()`, `get_sigsqs()` and `bart_machine_convergence_diagnostics()`, in all languages: the "avg sigsq estimate" of a heteroskedastic model is a constant, the squared range of the response, and not its noise, which
  `bart_machine_get_sd_posterior()` gives. Which values of R-hat are usual, and when to worry.
* Help of `check_calibration()`, in all languages: a check that is passed is an average over the records; how to look at the coverage by the size of the prediction.
* The message with which functions such as `investigate_var_importance()` and `pd_plot()` refuse a heteroskedastic model says what to do instead.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **Agents without any knowledge of bartMachine tried it** (2027-01-01), with the help, the READMEs, the recipes and `llms.txt` only: in R, Python and Go (prices of 600 houses with intervals and the columns that matter; the
      probabilities that 800 customers leave) and with R's MCP server alone (a causal and a survival model, the saved model opened in Python). The data were simulated, so the truth is known. All four finished, and their answers
      were good. Houses (R, Python, Go): RMSE on 20 new prices 36.6, 38.5 and 39.4 (a default model: 38.2), true coverage of their 90% intervals 0.92, 0.91 and 0.92, and the error that they told to expect, 38.8 to 39.6, was right
      (39.6 on 4,000 new houses for a default model). Customers: AUC 0.88 to 0.89 (the true probabilities: 0.88), Brier score 0.107 to 0.108 (0.101). Causal effect 6.25, interval 5.41 to 7.08 (truth 6.13; the difference of
      the means -0.10), the same in Python from the saved file; survival at 6, 12 and 24 months within 0.03 of the truth. What misled them is repaired: a bug of R's MCP server (an argument matched partially), fields of the
      servers' answers that nothing explained, wrong names in the help, rules of SKILL.md that hold in R only, and silence about the limits of variable selection, of a passed calibration check and of the printed sigma^2 of a
      heteroskedastic model. R's server now reads all arguments exactly (`mcp/test_server.py` failed before). No seeded result changed.
- [x] **Why `var_selection_by_permute()` leaves out a factor that matters** (`calibration/inference/var_selection_strong_predictors.R`): it works as in the article. The proportions sum to 1, so the two strongest predictors push the
      others below their own proportions under permuted responses. In 15 simulated data sets the neighborhood, whose levels differ by up to 100 with a noise of about 34, was never selected, and in 13 of 15 once the effects of the two
      strong predictors were taken out of the response. Adding up the proportions of a factor's dummies does not help (0 of 15, also with the factor as one number), so a selection by whole factors would not repair it.

## ROADMAP
- "(2.4.0) Let agents without any knowledge of bartMachine try it ...": remove, done.
- New item, no version planned, not decided: "- [ ] (not decided) What the summary of a heteroskedastic model prints instead of 'avg sigsq estimate after burn-in', which is a constant there (the squared range of the response) and made three
  of three agents think that the fit had failed: for example 'noise sd s(x) over the training rows: from 16.5 to 62.2', and nothing under sigsq in the diagnostics. It changes R, 13 languages and the reference results."
- New item, no version planned, not decided: "- [ ] (not decided) `check_calibration()`: the coverage of the intervals by quarters of the prediction (or by a given column), as a table and a plot, with a test. Three of three agents wrote that
  loop themselves, and a model with constant noise passed the check with 75% coverage of its 90% intervals in the dearest quarter."
