# Quantile BART: intervals of extreme quantiles by the bootstrap (a study)

## FINISHED: 2.3.1
- [x] Quantile BART: intervals of extreme quantiles by the bootstrap (`calibration/quantile_bart/bootstrap/`; no code of the package changed). With 100 full refits to resampled records, 40 replicates, the estimate +- 1.96 standard deviations of the refits covers the 0.95 quantile with 0.80 and 0.85 (500 records, skewed
      and normal noise) and 0.88 and 0.92 (2,000), where the credible intervals cover 0.71, 0.81, 0.74 and 0.81 and the true sampling variance would give 0.91, 0.90, 0.94 and 0.93. The rest is bias, which neither the basic interval nor a bias correction removes. At the median and the 0.05 quantile it covers 0.98 to 0.99
      and gains nothing. 50 refits are enough, at the time of 50 fits. The copies of records in a resample distort the refits (they overfit). Recommendation: no option as a repair; the README has a proposal for the function if it is wanted, and what shorter refits and refits to half of the rows cost and save.

## ROADMAP
- Remove "Quantile BART: intervals of extreme quantiles by the bootstrap", or, if the function is wanted anyway, replace it by an item for `calc_bootstrap_intervals()` as proposed in `calibration/quantile_bart/bootstrap/README.md`. Before that, refits to half of the rows without replacement (percentile intervals) deserve a run with
  new data: they did best at the 0.95 quantile here, but on 10 replicates only.
