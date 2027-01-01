# The default of variance_prior_sd, tested once more

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **`variance_prior_sd` stays 1.5: 1 was tested against it once more, on data not used before** (`calibration/variance_prior_sd_confirm/README.md`; 65 real data sets, 24 simulations, 52,480 fits, the rule with a bounded score fixed beforehand). On the real data 1 has a CRPS of 1.0023 (0.0009)
      and an RMSE of 0.9991 (0.0013) times those at 1.5, and a log density x 100 lower by 1.04 (0.22). It is better only where the mean jumps in a few rows (simulations: RMSE 0.907 (0.021)).
