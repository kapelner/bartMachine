# bartMachine 2.0.0 against 1.4.5 in the calibration study

`run.sh` runs `calibration/run_study.R` with two versions of the package on the same simulated data, real data and folds, and `compare.R` compares
them replicate by replicate. Run in December 2026 with 20 replicates of every simulation (200 trees, four chains, 250 burn-in
iterations), without the other BART packages, `bartMachineCV` and the downloaded collections (OpenML-CTR23, PMLB). Output: `results.txt`.

No difference was found. Of 1,607 comparisons (a metric in a setting) 4.0% had p < 0.05 and 0.5% p < 0.01, as expected by chance, and the smallest p-value, 0.004, is
far from the limit of 3e-5 for so many tests.

| | 1.4.5 | 2.0.0 |
|---|---|---|
| RMSE of f, simulations | 0.789 | 0.787 |
| Brier score | 0.0995 | 0.0995 |
| Coverage of the 95% credible intervals of f | 98.2% | 98.2% |
| Coverage of the 95% prediction intervals | 94.6% | 94.6% |
| Split R-hat of sigma^2 | 1.245 | 1.246 |
| Share of extreme ranks in the approximate simulation-based calibration (0.200 expected) | 0.218 | 0.219 |

So what `calibration/REPORT.md` says about 1.4.5 and the other packages holds for 2.0.0, except for the times. (The times in
`results.txt` come from a busy machine. `scripts/speed` measures them properly.)
