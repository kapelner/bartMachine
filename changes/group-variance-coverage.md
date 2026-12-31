# Random intercepts: a half-Cauchy prior of the standard deviation between groups

## NEWS: Changes in results
* **Models with `random_intercepts` give other results than in 2.3.0, also with the same `seed`**: regression, classification and ordinal models, with or without `linear_covariates`, `censored`, `heteroskedastic`, `quantile` or
  `response_transform`. All other models are unchanged, and saved models predict as before. The standard deviation between the groups, tau, has a half-Cauchy prior now, with the scale `sqrt(sig_sq_est)` (1 for classification and ordinal
  responses), in place of an inverse gamma prior of tau^2 that kept tau^2 too large. What to expect: the draws of `tau_sq` in `get_linear_part()` are lower, much lower if the groups differ little, and their 95% interval covers the true value in 92 to 97 of
  100 simulated data sets. Before, it did so in about 78 of 100 with 20 groups whose variance was that of the noise, and never when it was a tenth of that. Predictions hardly change if the groups differ clearly; with many small
  groups that differ little they are more accurate (an RMSE up to 6% lower in simulations; 14% if the groups do not differ at all). There is no option for the old prior.
* With many small groups that differ little, tau^2 mixes slowly: before you use its interval, look at its effective sample size, which `bart_machine_convergence_diagnostics()` now reports, and draw more samples or use `thin` if it is small.

## NEWS: New functions and options
* `bart_machine_convergence_diagnostics()` of a model with `random_intercepts` also checks the variance between the groups (`tau_sq`): R-hat, the effective sample sizes and Geweke's z. In the other languages it is quantity 5 of the results, after the number
  of leaves. `max_rhat` and `converged` count it too.

## FINISHED: Random intercepts: the interval of the variance between groups
- [x] (Investigation.) With 20 groups the 95% interval of tau^2 covered 0.82 (n = 500) and 0.77 (n = 2,000) in `sim-grouped`. The cause is the prior, InvGamma(1, s0) with s0
      the residual variance of a linear regression (5.6 there, against a variance between groups of 1). With 1,000 replicates the coverage is 0.778 and 0.797 (standard error 0.013), and 0.799 and 0.801 from the same prior on the
      same data with the true intercepts known, without BART. With InvGamma(0.5, 0.05 s0) the same fits cover 0.950 and 0.943. Ruled out: mixing (chains 20 times as long give the same intervals), the study's true
      value (the population variance is right) and the sampler (exact posterior of a small problem, tau^2 given the intercepts, `dbarts::rbart_vi` with the same prior). The difference between the two n was chance. With tau^2 = 0.1
      the interval never covers, and the smaller prior lowers the RMSE by 1.9% (20 groups) and 5.5% (100 groups of 5 records). `calibration/sampler_additions/group_variance/`.
- [x] The half-Cauchy prior tau ~ C+(0, sqrt(s0)) (scale 1 for classes) as an experimental, undocumented option, off by default: `options(bartMachine.experimental_group_prior = "half-cauchy")`, `Augmentation::group_half_cauchy`.
      With it off every seeded result is the same (`bit-identity 875387b5 tree`, with new fits with random intercepts). Checked against the exact posterior of tau^2 in a small problem (largest |z| 1.6) and against its prior in
      `cpp_tests/test_augment.cpp`; both fail for a deliberately wrong draw. Compared with today's prior by a rule written before the runs: with tau^2 = 0.1 it covers 0.92 to 0.94 where today's covers 0, the RMSE is 5.6% lower with
      100 groups of 5 records and nowhere more than 0.1% higher, and six real data sets show no difference. Two classes and ordinal responses have the defect too (coverage 0.11 to 0.26 with tau^2 = 0.1). It does not meet the rule: with
      100 small groups R-hat of tau^2 is above 1.05 in 95% of the fits (effective sample size 14), and the lower end of the interval is unreliable at the default length. `calibration/sampler_additions/group_variance/`, part 2.
- [x] An interweaving step for the experimental half-Cauchy prior (always on with it): tau and the random intercepts are multiplied by one factor, two random numbers and a pass over the groups per sweep. With 100 groups of 5 records and tau^2 = 0.1 the effective sample size of tau^2 of 1,000 draws goes
      from 14 to 46 (7 to 95 with tau^2 = 0; 27 to 96 with two classes), and the lower end of its interval from 2.6 times too high to within 11%. Coverage and RMSE do not change. Checked against the exact posterior (largest |z| 0.74; two wrong versions fail), and against chains without the step with every
      other part of the model. At most 0.7% of a sweep, 3.9% with a group for every record. By the rule written before the runs it does not become the default: R-hat of the predictions is 0.015 above today's prior where 0.01 is allowed. `calibration/sampler_additions/group_variance/`, part 3.
- [x] The half-Cauchy prior with this step is the default since 2.4.0, for all kinds of response, by decision of the maintainer on 2026-12-31, though it narrowly missed the rule written before the runs: under the old prior the interval of tau^2 never covers when the groups differ little,
      predictions are never noticeably worse, and 2.4.0 is the first 2.x on CRAN and the first release of the other languages. No option for the old prior. The experimental option is gone; the engine has `Augmentation::group_scale_sq`. `bart_machine_convergence_diagnostics()`
      reports tau^2 in R, C, C++, the 13 languages and the MCP servers. The reference models with random intercepts are renewed; model files of before load and predict as before.

## ROADMAP
- Remove "Find out whether it is the prior of the variance, slow mixing or the definition of the true value in the study" (section "Random intercepts: the interval of the variance between groups"): answered, and the prior replaced. The section can go.
