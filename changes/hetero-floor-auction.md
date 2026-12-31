# A floor on the noise of heteroskedastic models, and auction_verification

## FINISHED: Calibration
- [x] A floor of 0.01 of the prior estimate of sigma on s(x) (`calibration/hetero_noise_floor/`, run 53021060996, 17,400 fits, none failed; the rule in 2dc19563, before any result). On 48 new problems with many equal responses 377 of 1,920 fits explode without it and 35 with it, CRPS 0.742 (0.088); on 39
  others nothing changes (0.999 (0.002)). The rule recommends it as an option, off by default, not always on: it harms where the prior estimate is 10 times too large, and in regions of truly tiny noise. s(x) becomes huge because the variance trees hold large values of both signs that cancel for most rows only.
- [x] Why the RMSE on `auction_verification` is 3 times that of the constant variance (`calibration/hetero_auction/`, runs 53021060996, 53030180314, 53031637917, 2,620 fits): the chains are too short and take a cliff of the mean for noise. 0.88 (0.12) after a burn-in of 100,000, 0.43 (0.02) after 25,000 from a start at a constant
  variance. stochtree does the same; no bug. The same cause on fps_benchmark and naval_propulsion_plant, partly on video_transcoding and socmob.

## ROADMAP
- Remove both items of "Heteroskedastic models: a floor on the noise, and the error of the mean". For the maintainer to decide, and to add if wanted:
- [ ] (No version planned.) An option for the floor on s(x), off by default, in all languages: what it takes is in `calibration/hetero_noise_floor/README.md`.
- [ ] (No version planned.) `constant_variance_share` (branch `hetero-mean-first`, not merged): `auction_verification` is new evidence for it (RMSE 0.70 instead of 2.68 at a burn-in of 2,500).
- [ ] (No version planned.) `predict()` with `response_transform = "log"` and `heteroskedastic = TRUE` gives the posterior mean of exp(f + s^2 / 2), which rare draws of s can make astronomically large (`calibration/hetero_auction/README.md`): offer the median, or warn.
