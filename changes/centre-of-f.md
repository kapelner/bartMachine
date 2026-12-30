# The centre of the prior of f does not matter for skewed responses (a study)

## FINISHED: Accuracy against the other BART packages
- [x] **Centre of f at the midrange or the mean of y** (side finding of the study of heteroskedastic models: stochtree better than bartMachine on r_cpu). Not the cause, and no change: `calibration/centre_of_f/`, runs 52796574280, 52803236155,
      52816825291. On r_cpu (200 splits, same priors) stochtree has 0.683 (0.021) of bartMachine's RMSE; with bartMachine's split values 0.966 (0.020), and bartMachine with split values uniform over the node's range 0.707 (0.019). The centre alone:
      1.001 (0.005) over 15 pairs of settings. On the 30 sets of OpenML-CTR23 that the repository does not have, mean / midrange is 0.998 [0.996, 1.001], on the 13 skewed ones 0.996 [0.991, 1.002]; with k by cross-validation 0.999. The rule,
      committed beforehand, says neither a new default nor an option. For a positive skewed response a model of log y is the better remedy (MAE 0.887 [0.791, 0.994] on 10 new skewed sets).
      Correction of the entry on r_cpu above: stochtree's split values are uniform over the node's range, not data-based; it lost there because of its default of at least 5 rows in a leaf (3.1 times the RMSE).

## ROADMAP
- New item, for the next version: `calibration/run_study.R` can no longer download OpenML-CTR23, since OpenML's JSON now holds the input of a task as XML text (`task$input$value`), so the shards bench-ctr23-1..4 of the calibration
  study would lose their data sets. `ctr23()` in `calibration/centre_of_f/data.R` reads both formats.
