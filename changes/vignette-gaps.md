# R's vignette tells the new features of 2.4.0

## NEWS: Other
* The vignette has a section on quantile BART, nonparametric errors and counts, an example of `multiclass_method = "logit"`, and a plot of `bart_machine_watch()`. Its list of changes names the new options for cross-validation, `variance_prior_sd`
  the half-Cauchy prior of random intercepts, `sparse_covariates_only` and the sampling error, and it points to `vignette("burn-in")`.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **R's vignette compared with what was merged for 2.4.0, and its gaps filled.** All its examples but the hour-long `rmse_by_num_trees` were run again with 2.4.0: only times, and the progress of the builds in the background, differ from what was
      stored. The 2,831 references of the other languages' vignettes to R's blocks were moved (`r_lines.py check`).

## ROADMAP
- New item, for 2.4.0 or later: the section on quantiles, errors of any shape and counts, and the example of `"logit"`, in the vignettes of the 13 other languages (R's blocks are in `bindings/vignette/r_outputs.txt`).
- When `hetero-mean-first` (`constant_variance_share`) is merged: a sentence on it in the list of changes and in the section on heteroskedastic BART of R's vignette.
