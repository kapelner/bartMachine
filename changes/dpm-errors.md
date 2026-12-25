# Nonparametric errors: a Dirichlet-process mixture (DPMBART)

## NEWS: New options
* `bartMachine(..., nonparametric_errors = TRUE)`: the errors of a regression are a Dirichlet-process mixture of normals instead of normal (DPMBART, George et al. 2019), so
  they may be skewed, have several modes or heavy tails; `error_prior` changes the prior, whose defaults are the paper's: `nu = 10` and `q = 0.95` for the clusters' variances,
  `mean_scale = 10` for their means, `max_clusters` a tenth of the records and `power = 0.5` for the concentration, which is sampled. Predictions are E(y | x), prediction intervals the
  quantiles of the mixture. `get_error_density()` gives the estimated density of the errors with its credible intervals and the number of clusters in every draw. It can be
  combined with `linear_covariates`; other additions to the sampler are refused. Such models are saved as a kind of their own (38). See "Nonparametric errors" in `?bartMachine`.

## FINISHED: Quantile BART and nonparametric errors
- [x] "DPMBART-style errors: a Dirichlet-process mixture giving each record a cluster mean and variance, with an exact check." Built (branch `dpm-errors`): `src/bart_dpm.{h,cpp}`,
      y = f(x) + mu_i + sigma_i z, (mu_i, sigma_i^2) ~ G ~ DP(alpha, G_0), G_0 conjugate. The trees see y - mu_i with the weight 1 / sigma_i^2, sigma^2 fixed at 1. Every iteration:
      a sequentially allocated split-merge step (Dahl 2005), the cluster of every record with the means and variances integrated out (Neal 2000, algorithm 3), these, then alpha
      on a grid of 100 values. Prior as in the paper: nu = 10, q = 0.95 (lambda), k_s = 10 (kappa from the largest OLS residual), alpha between those of about 1 and n / 10 clusters
      with the power 0.5 (the closed forms of Rossi's bayesm). f is reported as E(y | x), f plus the mean of the errors in the draw. The predictive distribution of a kept sample is its
      clusters' normals and, for a new cluster, a t distribution, exactly: intervals are its quantiles, nothing is truncated or simulated. Model file kind 38 (variable-length draws,
      every count checked), `.rds` export with `fit$errors`, reference predictor. Refused: heteroskedastic, random intercepts, censoring, ordinal and class responses,
      `response_transform = "log"` (E(y | x) would be infinite: t tails), warm starts, and everything that refits the model.
      Evidence:
      - The Dirichlet-process step with f fixed (`cpp_tests/test_dpm.cpp`): the 203 partitions of six records against the closed forms, the means and variances of the records' clusters, alpha
        and the predictive density, for a fixed and a sampled alpha and two base measures. With 20 runs x 4,000,000 draws at three sets of seeds: total variation 0.0002-0.0006, mean z^2
        0.70-1.37, largest abs z 3.9 (the file says how to repeat it with other seeds and draws).
      - The whole sampler (`calibration/stationarity/exact_check_dpm.R`): the joint posterior of the tree (71) and the partition (52) of five records, leaf values and cluster parameters
        integrated out by quadrature. All 12 comparisons pass, also with other seeds and more draws. 16 runs x 200,000 draws:

        | check | total variation, joint / tree / partition | mean z^2 | largest abs z |
        |---|---|---|---|
        | fixed alpha | 0.0138 / 0.0079 / 0.0015 | 1.20 / 1.88 / 0.98 | 2.9 / 3.6 / 3.8 |
        | sampled alpha | 0.0134 / 0.0076 / 0.0010 | 0.86 / 1.41 / 0.62 | 2.5 / 3.5 / 2.9 |
        | nu = 3, change any node | 0.0130 / 0.0058 / 0.0014 | 1.22 / 1.46 / 0.95 | 3.0 / 3.0 / 2.8 |

        The 1.88 was 0.64 with 24 runs x 400,000 draws of other seeds and 1.17 with 24 x 1,000,000.
      - Calibration (`calibration/dpm_errors/`): forest_fires' 95% intervals cover 0.975 (0.009), where the variance forest's cover 0.913 (0.018) and the default's 0.950 (0.009) with a 36% larger
        width; on simulated skewed and heavy-tailed errors the RMSE of f is 10-16% (n = 250) and 17-39% (n = 1000) lower than the default's; on normal errors nothing is lost. A fit takes
        about as long as a heteroskedastic one. With an x-dependent spread the heteroskedastic model is much better.
      - A finding on the way: without the split-merge step the chains stayed at one cluster on 1,000 records with two well-separated modes.
      - Runs: `checks`, `test-cpp`, `sanitize address`, `test` (4458 expectations, one skipped) and `bit-identity 98d11ae tree` pass; `test-lang` for Python and Julia. Not run, as the machine was
        short of space: `test-lang` for the other 11 languages, `check`, `sanitize thread`, fuzzing.
      Decided by the user (2026-12-24): the paper's prior stays the default. With two narrow modes the paper's base measure widens the clusters; `error_prior = list(nu = 3, q = 0.9)` was better there (interval score 3.62 against 3.93), but had a
      higher RMSE for heavy tails at n = 250 (0.625 against 0.583); `?bartMachine` says when to change it.

## ROADMAP
- Remove "DPMBART-style errors" from "Quantile BART and nonparametric errors" (2.4.0), and add there:
- [ ] `bartMachine (nonparametric_errors)` and `get_error_density` for every language (`missing` in `bindings/parity.csv`): the option with `error_prior`, reading the files
      of kind 38 (which every package refuses now with a message), the intervals (`response_intervals` in `bart_augment.h`) and the MCP servers. (2.4.0)
