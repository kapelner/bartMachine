# The warning about means that a few extreme draws rule, where it was missing

(The NEWS entry is that of `summarize-posterior-via.md`, which was extended.)

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The warning about unreliable means of models of log(y) also for the held-out errors of a summary and in the MCP servers' `cross_validate`.** R's `summary(new_data = , new_y = )` and `plot_y_vs_yhat()` had it, through `predict()`. The engine's
      `ExtendedModel::held_out_errors()` (`bart_extended_held_out_errors()`) now gives `unreliable_means`, as `predict()` does: Python, Julia, MATLAB and Stata always warn, the other languages have the count in the list of the summary and the text with `verbose`. Stata's
      `plot_y_vs_yhat` warns, and Ruby's takes `verbose`. `cross_validate` of the three MCP servers says it in `warnings`, in the same words as `predict`. The checks with new data, `log_predictive_density()`, `rmse_by_num_trees()` and the in-sample statistics are on the scale of log(y) and need none. No number changed.
