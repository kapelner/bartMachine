# The error rates of var_selection_by_permute() with its current cutoffs

## FINISHED: 2.3.0: new models that keep the core assumption
- [x] The selection part of `calibration/inference/null_rates.R` rerun with the cutoffs of `var_selection_by_permute()` since 2.1.0's correction, and its
  two rows in `calibration/inference/README.md` renewed. On 200 data sets without signal each (commit 6717f94, 100 records, 5 predictors, 3 replicates, 40
  permutations; at most 2/41 = 4.9% promised), the local rule selects 2.3% (standard error 0.45%) of the useless predictors in regression and 1.6% (0.38%) in
  classification. Global max selects anything in 1.0% (0.71%) and 0.5% (0.50%) of the data sets, global SE in 1.0% (0.71%) of both. With the old cutoffs it was
  3.5-3.9% and at most 2.5%. The script has a new optional argument, `selection`, that runs only this part.

## ROADMAP
- Remove "Rerun the selection part of `calibration/inference/null_rates.R` with the new cutoffs of `var_selection_by_permute()`, and renew its two rows in
  `calibration/inference/README.md`" (2.3.0): done.
