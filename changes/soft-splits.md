# Soft splits: a prototype for regression behind soft_splits = TRUE

## NEWS: New options
* `bartMachine()` and `build_bart_machine()` have the experimental argument `soft_splits`, a prototype for regression. With `TRUE` every split sends each record partly to the left and partly to
  the right (Linero and Yang 2018), so the fitted function is smooth. Only the prediction functions, `get_sigsqs()`, `print()` and `summary()` work with such a model; everything else stops with an error. The
  default is `FALSE`, which changes no result.

## FINISHED: 2.4.0
- [x] Soft splits: the prototype on regression and its comparison with bartisan (`calibration/soft_splits/`, branch `soft-splits`). `soft_splits = TRUE` has the logistic gate, the joint draw of the leaves, the moves by the marginal
      likelihood of the whole tree, a bandwidth per tree and predictions as sums over all leaves; its posterior is checked against an independent calculation. RMSE of f relative to ordinary bartMachine over 12 simulated cells: 0.748 (SE 0.005),
      0.54 and 0.65 on Friedman #1 with n = 1,000 and 250 (lower in 40 of 40 replicates). RMSE of y on 12 real data sets: 1.007 (0.010), and 0.979 (0.011) for bartisan. Time: 5 to 10 times. Level with bartisan at a third of its time.

## ROADMAP
- "Soft splits (bartisan-style), research project": tick the last item (the prototype). Add before the others: "Decide whether to go on: the prototype gains 35% to 47% on smooth simulated functions (11% to 23% under strong noise) and nothing on average on 12 real
  data sets. First split two-valued predictors hard, sample k and lengthen the burn-in, then compare on the real data of `calibration/stationary_prior/` with a rule fixed in advance." Replace "with no loss on a step function" by "with a
  loss of 7% on a step function at n = 1,000 that a burn-in of 2,000 removes", and "3-6x slower" by "5-10x slower than ordinary bartMachine (bartisan: 14-38x)".
- The option is merged as an experiment in R only (the row `bartMachine (soft_splits)` of `bindings/parity.csv` is `n/a` in every language). The go rule of the comparison on real data, set by the maintainer on 2026-12-25 before it was run:
  go on only if the test RMSE is at most 0.98 of the default's, the upper limit of its 95% interval is below 1, and the coverage does not fall.
