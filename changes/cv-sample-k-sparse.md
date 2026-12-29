# bartMachineCV compares a drawn k and models without the sparse prior

## NEWS: New options
* `bartMachineCV()` has two new arguments. `sample_k_cvs = c(FALSE, TRUE)` compares models whose `k` is drawn along with the trees (`sample_k = TRUE`) with those of the fixed values in `k_cvs`: one more setting for each combination of the others. `sparse_cvs = c(TRUE, FALSE)` compares models with and without the sparse prior, which doubles the grid. Both work with every `search` and for ordinal models, and are in all 13 languages. By default neither is compared, and results do not change.

## FINISHED: 2.3.1: for CRAN and the registries of the other languages
- [x] **`sample_k_cvs` and `sparse_cvs` in bartMachineCV** (R, C, C++ and the 13 languages; `test-cv-sample-k-sparse.R`, cases `cv_flags` and `flags_random` of `bindings/reference/studies` and `ordinal`). Asked for after the investigation of
      pymc-bart's advantage on linear functions, whose cause was a leaf standard deviation of 0.4 of ours. Seeded fits without them are bit-identical.
- [x] **The default grid of bartMachineCV stays** (2.4.0). A drawn k, models without the sparse prior and k = 7 were compared on 31 problems, 6 replicates each, with the rule fixed beforehand (`calibration/cv_grid_study/README.md`,
      `results_sample_k_sparse.txt`): the largest gain for regression is 0.51 points of loss (standard error 0.27) for 3.3 times the work, for classification 0.66 (0.59) for 1.9 times. A drawn k alone instead of the grid is worse (+2.53 points).
