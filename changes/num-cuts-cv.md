# bartMachineCV can cross-validate num_cuts (num_cuts_cvs); the calibration study measures saved model files

## NEWS: New options
* `bartMachineCV()` has a new argument `num_cuts_cvs`, a list of choices for `num_cuts` (the split point grid) to
  cross-validate over, e.g. `num_cuts_cvs = list(NULL, 100)`. `NULL` stands for the nodes' distinct values. The
  default `list(NULL)` leaves results unchanged. Each value adds the work of a whole grid (or search), and when
  `num_cuts` is cross-validated, `cv_stats` gets a last column `num_cuts`. A `num_cuts` given through `...` is used
  by every model, as before; giving it together with `num_cuts_cvs` is an error.

## FINISHED: Split points on a uniform grid (`num_cuts`)
- [x] **`num_cuts_cvs`: the split point grid in bartMachineCV** (2.3.0). The default `list(NULL)` gives the same
      fit and the same `cv_stats` as not giving it. Each value runs the grid (or the search) once on the same folds
      and seed, and a tie goes to the earlier value.
      Tests: `tests/testthat/test-cv-num-cuts.R` (the default is identical; `num_cuts` through `...` is identical to
      a one-value list; the errors of each value match its own run; classification; search; validation).
      Whether `list(NULL, 100)` should become the default is open (ROADMAP).
- [x] **The calibration study measures the saved model files** (2.3.0). `calibration/competitors.R` has a new
      `model_sizes()`, which records three new sizes for every package and fit:
      - `model_file_mb`: the file written by each package's documented way of saving, with its default compression
        (`saveRDS()`, gzip; stochtree's JSON file);
      - `export_mb`: the `bart_machine_export()` file, without the training data;
      - `engine_file_mb`: the `bart_machine_save()` file, from 2.3.0 on.

      The existing `model_mb` is unchanged. `analyze_study.R` reports them per simulation setting and per real
      dataset, plus a table of bartMachine's sizes on every real-data collection.

## ROADMAP
- New item for 2.3.0 (or the next version), under "Accuracy against the other BART packages" or the CV grid items:
  **Decide whether `num_cuts_cvs = list(NULL, 100)` joins bartMachineCV's default grid.** Run bartMachineCV with
  and without it on the real-data collections (the repository datasets, OpenML-CTR23 and PMLB), with the folds and
  harness of `calibration/cv_grid_study`. Measure held-out RMSE and Brier score, coverage, the run time (twice the
  grid) and how often CV picks the wrong setting on small datasets.

  Evidence so far: the grid gains on r_cpu (raw y) and on the letter datasets, costs 7.5% on r_concretedata and
  3.6% on r_boston, and is neutral on five other datasets (FINISHED.md, 1.4.5).
