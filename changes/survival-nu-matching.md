# num_time_points of the survival models comes after `...`, so that nu is not taken for it

No NEWS bullet: the three functions are new in 2.3.0 and unreleased, and their bullets under "New functions" name neither
`num_time_points` nor the order of the arguments, so they stay true as they are.

## FINISHED: Discrete-time survival (under 2.3.0, Wrappers on the existing fits)
- [x] **`nu` was taken for `num_time_points`**: `bart_machine_survival()`, `bart_machine_competing_risks()` and
      `bart_machine_recurrent()` had `num_time_points` before `...`, so R's partial matching completed `nu = 10`, the prior's
      degrees of freedom, to it: the grid became 10 quantiles of the times, `nu` stayed 3, and nothing was said. (These are probit
      models, whose noise variance is fixed, so `nu` itself changes nothing in them: the harm was the coarser grid.)
      `num_time_points` now comes after `...`, as the own arguments of `bartMachineCV()` and `k_fold_cv()` do, and is matched by
      its full name only. A number given by position in its old place goes to `conf_level`, which refuses it (a grid has at least
      2 points). No caller in the repository gave it by position. Tests in `test-survival.R`: `nu` arrives as `nu` and leaves the
      grid and the models alone, and no exported function that passes `...` on to a fit has an argument before `...` that the name
      of an argument of `bartMachine()` would be completed to.
- In the first entry of the same heading, the signature is now
  `bart_machine_survival(X, time, event, conf_level, ..., num_time_points = NULL)`.
