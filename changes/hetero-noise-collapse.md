# Why the noise estimate of heteroskedastic models can shrink to almost 0

## FINISHED: Calibration
- [x] The collapsing noise estimate of `heteroskedastic = TRUE` (`calibration/hetero_noise_collapse/`, run 52850252226, 15,407 fits, none failed). Where the training responses of a region are all equal, the posterior of s(x)
  itself lies near 0: the sampler agrees with the exact posterior in a case that can be computed. It happened with 60% or more equal responses, hardly ever below 25%, and the mean's chains then stop moving. By the rules fixed beforehand neither another prior, nor a floor, nor a warning is
  recommended, but to document it.

## ROADMAP
- New, for the maintainer to decide: a floor on s(x) of 0.01 of the prior estimate of sigma (prototype: `calibration/hetero_noise_collapse/floor_prototype.patch`). It did not pass the rules fixed beforehand, but looked at afterwards it
  removes the huge intervals and part of the loss in RMSE at no measurable cost elsewhere. It needs a new rule and data not used in the study.
- New: the text of `heteroskedastic` in `?bartMachine` and the vignette: not for a response with many equal values (many zeros, few levels); use the count, hurdle or ordinal model.
