# The interval of the variance between groups: the prior is why it covers too little

## FINISHED: Random intercepts: the interval of the variance between groups
- [x] (Investigation; no default changed.) With 20 groups the 95% interval of tau^2 covered 0.82 (n = 500) and 0.77 (n = 2,000) in `sim-grouped`. The cause is the prior, InvGamma(1, s0) with s0
      the residual variance of a linear regression (5.6 there, against a variance between groups of 1). With 1,000 replicates the coverage is 0.778 and 0.797 (standard error 0.013), and 0.799 and 0.801 from the same prior on the
      same data with the true intercepts known, without BART. With InvGamma(0.5, 0.05 s0) the same fits cover 0.950 and 0.943. Ruled out: mixing (chains 20 times as long give the same intervals), the study's true
      value (the population variance is right) and the sampler (exact posterior of a small problem, tau^2 given the intercepts, `dbarts::rbart_vi` with the same prior). The difference between the two n was chance. With tau^2 = 0.1
      the interval never covers, and the smaller prior lowers the RMSE by 1.9% (20 groups) and 5.5% (100 groups of 5 records). `calibration/sampler_additions/group_variance/`.

- [x] The half-Cauchy prior tau ~ C+(0, sqrt(s0)) (scale 1 for classes) as an experimental, undocumented option, off by default: `options(bartMachine.experimental_group_prior = "half-cauchy")`, `Augmentation::group_half_cauchy`.
      With it off every seeded result is the same (`bit-identity 875387b5 tree`, with new fits with random intercepts). Checked against the exact posterior of tau^2 in a small problem (largest |z| 1.6) and against its prior in
      `cpp_tests/test_augment.cpp`; both fail for a deliberately wrong draw. Compared with today's prior by a rule written before the runs: with tau^2 = 0.1 it covers 0.92 to 0.94 where today's covers 0, the RMSE is 5.6% lower with
      100 groups of 5 records and nowhere more than 0.1% higher, and six real data sets show no difference. Two classes and ordinal responses have the defect too (coverage 0.11 to 0.26 with tau^2 = 0.1). It does not meet the rule: with
      100 small groups R-hat of tau^2 is above 1.05 in 95% of the fits (effective sample size 14), and the lower end of the interval is unreliable at the default length. `calibration/sampler_additions/group_variance/`, part 2.

## ROADMAP
- Remove "Find out whether it is the prior of the variance, slow mixing or the definition of the true value in the study" (section "Random intercepts: the interval of the variance between groups"): answered. In its place:
- [ ] (To be decided; no version planned.) Make the half-Cauchy prior of the standard deviation of the random intercepts mix well with many small groups, by interweaving or parameter expansion, and repeat the mixing designs of
      `calibration/sampler_additions/group_variance/`. Expansion alone raised the effective sample size of tau^2 from 33 to 276 there without BART, but lowered it from 408 to 114 with 5 large groups. If the rule is then met, make it the
      default (it changes the seeded results of all models with random intercepts), else a documented option `random_intercepts_prior` in R and the 13 languages.
