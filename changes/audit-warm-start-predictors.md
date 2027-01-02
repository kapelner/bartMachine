# The warm start with only some of the predictors: a study, not kept

## FINISHED: Mixing
- [x] **The warm start goes on scoring every predictor** (2027-01-02; `calibration/warm_start_predictors/README.md`; an idea of the algorithm audit, as in XBART and stochtree; the rule fixed beforehand). Ten variants: p/3 or sqrt(p) predictors, per node or per tree,
      at random or weighted by the splits so far. All failed the screen (18 real data sets and 18 simulated cells, 3,024 fits).
    - They save the time they promise with 100 or more predictors (a chain takes 0.45 of the time with p/3, 0.18 with sqrt(p)), but lose on `r_treemodel_high_p`, where the warm start is needed: RMSE 2.15 at best and up to 5.10, instead of 1.77.
    - The best, p/3 with weights, is no better than `num_warm_start = 2` (error 0.994 of it, SE 0.013) and no faster. The prototype is kept as a patch.
    - *A lead, noticed after the results:* without that data set, sqrt(p) per node with weights has 1.009 (SE 0.007) of the error of 5 full iterations in a fifth of the time; no warm start at all has 1.031 (0.014).
