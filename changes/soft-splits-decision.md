# Soft splits: the comparison on real data, and the full implementation is not planned

2.3.0 has soft splits as merged in 36582d39, so the bullet of `changes/soft-splits.md` in NEWS.md stays as it is. The second version (branch `soft-splits-2`, 584a1038) is not merged, by the maintainer's decision of 2026-12-26;
its own entry `changes/soft-splits-2.md` is on that branch only and is not to be pasted.

## FINISHED: 2.3.0, Soft splits (experimental)
- [x] Soft splits, step two (branch `soft-splits-2`, 584a1038, not merged: `calibration/soft_splits/README.md` and `PROTOCOL_2.md` there): two-valued predictors split hard, k sampled and a burn-in of 4,000, on 48 real regression sources (10 folds) against a go rule
      fixed before the run. **No-go.** Against the default of 2.3.0 the test RMSE was 0.924 (95% interval 0.876 to 0.975; at most 0.98 and an upper limit below 1 required: met), but the coverage of the 95% prediction intervals fell from 0.952 to 0.945 (by 0.0073,
      0.0046 to 0.0100; no loss allowed: missed). Ordinary trees with the same burn-in reach 0.953, and against them soft splits show no clear gain: 0.970 (0.931 to 1.010). Hard splits of two-valued predictors do not change the accuracy (1.006, 0.982 to 1.030).
      A fit took 38 to 79 times as long as a default one with 10 numeric predictors, and 23 to 28 times with factors.

## ROADMAP
- Remove "Soft splits (bartisan-style), research project" from 2.4.0, and its row in the table of versions. Its last item (the prototype and its comparison) is done; the others are not planned.
- Add under "Not planned", "Models":
  "- **Soft splits beyond the experimental option** (Linero & Yang 2018; as in bartisan): `soft_splits = TRUE` is in 2.3.0 for regression in R only. Classification, missing data, tree-based outputs, the model file and the other languages
    are not planned. On smooth simulated functions soft splits are clearly more accurate (RMSE of f about 35% to 46% lower on Friedman #1), but on 48 real data sources a version with a longer burn-in failed the go rule fixed in advance: test RMSE 0.924 of the
    default's, with coverage lower by 0.007, no clear gain over ordinary trees with the same burn-in (0.970, 95% interval 0.931 to 1.010), and fits 20 to 80 times as long. The branch `soft-splits-2` has the study. Revisit if users of the option ask for it, or if
    fits become much faster."
- "Smooth leaf functions (ridgeBART-style)", also under "Not planned": its last sentence, "Revisit only if soft splits prove too costly", no longer fits; remove it or say that soft splits were tried and are not planned further.
- "Smooth weak learners": "soft splits" (2.4.0) becomes "soft splits" above.
- After 2.3.0 is tagged: the reason in the row `bartMachine (soft_splits)` of `bindings/parity.csv` still says that the further development depends on the comparison on real data. Say that it is not planned (then `scripts/check_parity.py --write`).
- After 2.3.0 is tagged: add cases with only two-valued predictors to `calibration/stationarity/exact_check.R` with `sparse = TRUE`. They pass in a scratch copy (one tree, 6 records), and the check has none, though `Chain::sample_failed_picks` uses an approximation there.
