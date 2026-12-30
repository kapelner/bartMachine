# Heteroskedastic models can start their chains at a constant variance

## NEWS: New functions and options
* `bartMachine(heteroskedastic = TRUE, constant_variance_share = 0.5)` fits the mean at a constant variance during that share of the burn-in, before the variance forest gives the weights. Where a few rows have responses far
  from the rest, chains can otherwise take them for noise and stay there: in simulations with a jump of the mean in 4 to 10% of the rows it halved the held-out RMSE. It changes where the chains start, not the posterior. The
  default stays 0, as it made the predictive density of one small real data set much worse. With it, heteroskedastic models also take `num_warm_start`. `bartMachineCV()` and `k_fold_cv()` pass it on, and it is in all 13 language packages.

## FINISHED: 2.4.0
- [x] **A start of heteroskedastic models at a constant variance**, `constant_variance_share` (`calibration/hetero_mean_first/`, rules committed before the results, 12,960 fits on 32 problems). Held-out RMSE with a jump in 4% and 10% of the
  rows: 0.50 (0.08) of today's with half of the burn-in; no harm where the noise explanation is the true one. **Off by default**: no length met the rule for the default, because of r_cpu, whose log density fell by 6.3 (2.3) per response with half (median 0.7). The posterior is unchanged where chains converge.
  With the option off, results are bit-identical.
