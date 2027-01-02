# The summary of a heteroskedastic model gives its noise

## NEWS: Corrections
* `summary()` and `print()` of a model with `heteroskedastic = TRUE`, in all languages, print the noise over the training rows, such as `noise sd s(x) over 600 training rows: from 16.5 to 62.2, median 31`, in place of an "avg sigsq estimate
  after burn-in" that was a constant (the squared range of the response) and looked like a failed fit. The numbers are the posterior means of `bart_machine_get_sd_posterior()`, for a model of `log(y)` on that scale. A model loaded from a file, which
  has no training data, says so. The list has them as `noise_sd_min`, `noise_sd_median` and `noise_sd_max`, as has `glance()`; `sigsq_mean` and `glance()`'s `sigma`, which were that constant and its root, are now `NA` for such models. No draw and no
  prediction changed.
* `bart_machine_convergence_diagnostics()` of such a model says why sigma^2 has no R-hat: it is a constant there. The result has the new element `heteroskedastic`.
* The MCP servers give these three numbers in place of `sigma_estimate` for such a model.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The summary of a heteroskedastic model gives the range of its noise** (2027-01-02), decided by the maintainer, as all three coding agents that tried the package took the constant sigma^2 (416154.01) for a failed fit. The fit already computed
      s(x) at every training row with the in-sample means, so the range and the median cost only a sort, in the engine (`noise_range()` in `bart_augment.h`), and R and the 13 languages agree to the last bit. R's models with `run_in_sample = FALSE` use the
      up to 50 rows of the convergence line, and the line gives the number of rows. The model files have not changed, so a loaded model shows `NA` with the reason. In `bindings/reference` only the printed lines, `sigsq_mean` of the heteroskedastic
      models, the three new numbers and the mark `heteroskedastic 1` of their diagnostics changed.

## ROADMAP
- The undecided item on what the summary of a heteroskedastic model prints (it was proposed in `changes/agent-trial-fixes.md`, and is taken out there): done, nothing to add.
