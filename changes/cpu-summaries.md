# The models added since 2.0.0 are faster: their summaries use all cores, and exp, log and the normal cdf are vectorized

## NEWS: Speed
* The summaries (posterior means, standard deviations and intervals) of `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()`, `bart_machine_aft_survival()` and the effects of
  `bart_machine_bcf()` use the cores of `set_bart_machine_num_cores()`, in every language. Results are the same bit for bit, for any number of cores.
* The prediction intervals of models whose error variance differs between rows or that have additions to the sampler (`heteroskedastic`,
  `random_intercepts`, `linear_covariates`, censoring) take a fraction of the time, with the same results bit for bit.
* Vectorized `exp`, `log` and normal distribution functions, with the same results bit for bit. Preliminary times on one core: fits with
  `heteroskedastic = TRUE` and ordinal responses take about half the time or less, as do the class probabilities of multiclass probit models,
  `get_projection_weights()` and `bart_machine_aft_survival()`; default classification fits take about a quarter less.

## ROADMAP
- In the item on the next targets of the GPU (`changes/gpu-backend.md`), the two CPU fixes are done.
