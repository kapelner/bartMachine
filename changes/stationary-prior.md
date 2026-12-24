# Study: no default prior tried here is free of overfitting at stationarity in every setting; the defaults stay

## FINISHED: 2.4.0 (a new heading, unless the integration step prefers another)
- [x] A default prior that does not overfit at stationarity (`calibration/stationary_prior/`): ten priors screened on simulated data, the best two per setting confirmed on simulated data, 48 sources of real regression data and 61 of
      real classification data, burn-in 250 against 20,000. No regression candidate passes the rule fixed in advance, so the default prior and the burn-in of 250 stay. 200 trees with alpha = 0.3 comes closest: RMSE of f 0.921
      (SE 0.005) of today's default in simulations, but 0.993 (0.015, upper limit 1.023 against 1.02) on real data, at two to three times the time, and with 95% intervals of individual causal effects that cover 0.80 to 0.84.
      Classification needs no change. Today's default (`sparse = TRUE`) with long chains: RMSE of f 1.073 (0.010) at n = 1,000 and 0.991 (0.010) at n = 250 over six simulated functions, but test RMSE 0.928 (0.027) on real data.

## ROADMAP
- Section "The posterior predicts worse than an early-stopped chain": tick and remove the item "Study a default prior that does not overfit at stationarity", and its row "A default prior that does not overfit in long chains" (2.4.0) in the table of versions.
- Reword that section's introduction, which holds for the older default and Friedman #1 only: "With long chains today's default predicts worse on smooth simulated functions (RMSE of f +17% on Friedman #1 at n = 1,000, coverage of prediction
  intervals 0.958 -> 0.937 over the well-specified simulations), but not on real data (test RMSE 0.928 of that at burn-in 250, SE 0.027) nor in classification (`calibration/stationary_prior/`)."
- New item, no version: before any change of the default to 200 trees with alpha = 0.3, confirm it on new real data, run the components left out here (AFT, heteroskedastic forest, BCF, forest fires, multiclass, ordinal, random intercepts, linear part),
  and explain the lost coverage of individual causal effects.
