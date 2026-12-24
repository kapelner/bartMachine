# Log-linear BART (Murray 2021): multinomial logistic classification, Poisson and negative binomial regression

## NEWS: New features
* `multiclass_method = "logit"`: multinomial logistic classification with log-linear BART (Murray 2021), one forest per class and no reference class. It works with everything
  the other multiclass methods work with (posterior draws, credible intervals, `bartMachineCV()`, `cov_importance_test()`, `pd_plot()`, saving, ...). The default stays `"probit_independent"`.
* `bart_machine_count()`: Poisson and negative binomial regression for counts, with exposures; `predict()` gives the expected counts with credible intervals, exact prediction
  intervals of new counts and the probability of a zero. `bart_machine_save()` and `bart_machine_load()` take these models; so far only R reads their files.

## ROADMAP
- [ ] The log-linear models in every language: `bart_machine_count`, `predict.bartMachineCount`, `print.bartMachineCount`, `summary.bartMachineCount` and `bartMachine` with
      `multiclass_method logit`. The engine has them (`fit_count` and `count_at` in `bart_wrappers.h`, `MulticlassMethod::logit`); the C and C++ interfaces, the packages of every language and the MCP
      servers do not, and refuse their model files (kinds 15 and 23) by name.
