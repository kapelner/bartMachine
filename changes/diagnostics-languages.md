# The checks of models in the C++ and C interfaces

## NEWS: Other
* The C and C++ interfaces have the checks of fitted models: `bart_check_calibration()`, `bart_log_predictive_density()`, `bart_check_posterior_predictive()`, `bart_check_survival_predictions()`,
  `bart_check_causal_assumptions()`, `bart_check_systematic_error_regions()` and `bart_check_extrapolation()`, with R's numbers, the text that R prints (`bart_check_text()`) and R's plots
  (`bart_plot_check()`), for every kind of model but those with soft splits. The language packages follow.
