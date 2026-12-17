# bartMachine 2.0.0 against 1.4.5 in the calibration study

`run.sh` runs `calibration/run_study.R` with two versions of the package on the same simulated data, real data and folds, and `compare.R` compares
them replicate by replicate. Run in December 2026: eight simulations (20 replicates), the approximate simulation-based calibration, the repository's real
datasets, the 35 regression tasks of OpenML-CTR23, the 57 classification tasks of PMLB, and `bartMachineCV` on three simulations (200 trees, four
chains, 250 burn-in iterations). Not run: the other BART packages and `bartMachineCV` on the rest. Output: `results.txt`.

No difference was found. Of 3,309 comparisons (a metric in a setting) 3.8% had p < 0.05 and 0.7% p < 0.01, as expected by chance, and none was near the limit of
1.5e-5 for so many tests.

| | 1.4.5 | 2.0.0 |
|---|---|---|
| RMSE of f, simulations | 0.789 | 0.787 |
| RMSE relative to a random forest, 72 regression settings and datasets | 0.848 | 0.847 |
| Brier score, 96 classification settings and datasets | 0.107 | 0.107 |
| Coverage of the 95% credible intervals of f | 98.2% | 98.2% |
| Coverage of the 95% prediction intervals | 94.7% | 94.7% |
| Share of extreme ranks in the approximate simulation-based calibration (0.200 expected) | 0.218 | 0.219 |

This compares versions with each other, so it cannot show an error that both have. `calibration/stationarity` and `calibration/inference` test against what is
right.

So what `calibration/REPORT.md` says about 1.4.5 and the other packages holds for 2.0.0, except for the times. (The times in
`results.txt` come from a busy machine. `scripts/speed` measures them properly.)
