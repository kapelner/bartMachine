# Why the noise estimate of heteroskedastic models can shrink to almost 0

## FINISHED: Calibration
- [x] The collapsing noise estimate of `heteroskedastic = TRUE` (`calibration/hetero_noise_collapse/`, run 52850252226, 15,407 fits, none failed). Where the training responses of a region are all equal, the posterior of s(x)
  itself lies near 0: the sampler agrees with the exact posterior in a case that can be computed. It happened with 60% or more equal responses, hardly ever below 25%, and the mean's chains then stop moving. By the rules fixed beforehand neither another prior, nor a floor, nor a warning is
  recommended, but to document it.
