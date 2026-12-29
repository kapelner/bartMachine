# The interval of the variance between groups: the prior is why it covers too little

## FINISHED: Random intercepts: the interval of the variance between groups
- [x] (Investigation; no engine code or default changed.) With 20 groups the 95% interval of tau^2 covered 0.82 (n = 500) and 0.77 (n = 2,000) in `sim-grouped`. The cause is the prior, InvGamma(1, s0) with s0
      the residual variance of a linear regression (5.6 there, against a variance between groups of 1). With 1,000 replicates the coverage is 0.778 and 0.797 (standard error 0.013), and 0.799 and 0.801 from the same prior on the
      same data with the true intercepts known, without BART. With InvGamma(0.5, 0.05 s0) the same fits cover 0.950 and 0.943. Ruled out: mixing (chains 20 times as long give the same intervals), the study's true
      value (the population variance is right) and the sampler (exact posterior of a small problem, tau^2 given the intercepts, `dbarts::rbart_vi` with the same prior). The difference between the two n was chance. With tau^2 = 0.1
      the interval never covers, and the smaller prior lowers the RMSE by 1.9% (20 groups) and 5.5% (100 groups of 5 records). `calibration/sampler_additions/group_variance/`.

## ROADMAP
- Remove "Find out whether it is the prior of the variance, slow mixing or the definition of the true value in the study" (section "Random intercepts: the interval of the variance between groups"): answered. In its place:
- [ ] (To be decided; no version planned.) Replace the prior of the variance of the random intercepts, InvGamma(1, `sig_sq_est`), by a half-Cauchy on the standard deviation with scale sqrt(`sig_sq_est`), one more conjugate draw per sweep.
      It changes the seeded results of regressions with random intercepts. Before it: run it in the engine (it was measured without BART and by importance weights only), see to the slower mixing when tau^2 is near 0, and
      look at the fixed rate 1 of classification and ordinal models (`calibration/sampler_additions/group_variance/README.md`).
