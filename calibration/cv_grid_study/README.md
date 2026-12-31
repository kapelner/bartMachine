# Which hyperparameters should bartMachineCV try by default?

Decision for 2.0.0: **the default grids of 1.4.5 stay** (regression: k 2, 3, 5; (nu, q) (3, 0.9), (3, 0.99), (10, 0.75); 50 and 200 trees.
Classification: k 0.5, 1, 2; 50 and 200 trees. alpha 0.95).

`run.R` fitted a factorial over k, (nu, q) and the number of trees plus 40 points spread over all parameters (also alpha, beta, 20
to 400 trees) to 31 problems: simulations with a known f (n 250 and 1000; p = 200 in one) and the repository's real datasets, 92
replicates or splits in all. For every point it has the out-of-fold error that `bartMachineCV` sees, and the error on held-out
data, coverage and time of the final model. `analyze.R` then replays any smaller grid. Its output is in `results.txt`.
This is a part of the calibration battery, not all of it: it leaves out the large, the missing-data and the downloaded datasets.

Loss: the held-out error (RMSE or Brier score) of the model that cross-validation picks, in excess of the best point of the whole design, which
cannot be known in practice.

| | Regression | Classification |
|---|---|---|
| No cross-validation | 8.8% | 4.5% |
| **Default grid** | **7.2%** | **4.1%** |
| All of the factorial (2.5 times the time) | 6.9% | 4.1% |
| The best grid of the same size, in hindsight | 6.4% | 3.4% |
| A grid of the same size, chosen without the problem it is judged on | 7.9% | 4.5% |

* Grids that look better do so on the problems that chose them. Chosen on the other problems they were 0.6 points worse (standard error
  0.4) for regression and 0.4 (0.3) for classification. In hindsight the gain is one small dataset in each case (r_cpu, c_breastcancer).
* A larger grid costs time and gains little: what limits cross-validation is the noise of the out-of-fold error. Two splits of one
  problem pick the same point of the regression grid in 17% of the cases ((nu, q) in 22%, k in 84%, the number of trees in 81%).
* Every value of the regression factorial is picked in 10% to 52% of the runs. For classification, k = 1.5, 2 and 3 are picked in 83%, each other value in at
  most 7% and k = 5 never.
* Coverage of f is the reason not to go beyond k = 5 (regression) or 2 (classification). Where k = 5 is fixed, the worst problem covers
  81% (nominal 95%); for classification k = 3 covers 85% and k = 5 57%. Picked by cross-validation from the default grids, the
  worst problems cover 93% and 96%. A grid was considered only if it did not lower these.
* For classification, points with other alpha and beta lowered the loss to 2.6% to 2.9%, at five to eleven times the time and 1 to 2 points less
  coverage of f (worst problem 92% to 93%).

The final models have four chains, whatever is picked: a single chain under-covers f (the vignette, Section 4.5).

## Follow-ups for 2.2.0

All but `run_short.R` and `reweighting.R` replay the recorded runs, so they cost no new fits. Loss as above.

| Question | Script | Result |
|---|---|---|
| Do searches beat the grid for the same work? | `replay_search.R`, `results_search.txt` | Not within the default ranges. Over all recorded points 6.3% to 6.8% against 7.2% (regression) |
| Do short chains rank the settings as full ones do? | `run_short.R` (into `results_short/`), `replay_halving.R`, `results_halving.txt` | Well enough for successive halving; with 1/3 of the length everywhere +0.46 points (standard error 0.49) for regression, -0.27 (0.47) for classification. Hence the option `cv_chain_share`, default 1 |
| Can (nu, q) pairs share one model by reweighting? | `reweighting.R`, `results_reweighting.txt` | Yes: loss +0.07 points (0.26), 523 s instead of 994 s |
| Do repeated folds help classification? | `repeated_folds.R`, `repeated_folds.txt` | 10 repeats: -0.10 points (0.10), not worth ten times the work |

## The split point grid in the default grid? (2.3.0)

Question: should `num_cuts_cvs = list(NULL, 100)` (the default grid once with split values among the nodes' distinct values and once on a
grid of 100 evenly spaced cuts) be bartMachineCV's default? `num_cuts.R` fitted the default grids both ways on run.R's 31 problems,
92 replicates or splits, folds and seeds (2,592 fits, through `k_fold_cv()` and `bartMachine()`, 4 chains for the final model;
library at commit 80fe789 with uncommitted edits, 2026-12-18). `num_cuts_analyze.R` replays bartMachineCV both ways; its output is in
`results_num_cuts.txt`. Loss as above, but against the best of the 36 (regression) or 12 (classification) points fitted here.

| | Regression | Classification |
|---|---|---|
| Default grid | 10.8% (8.2) | 3.5% (1.9) |
| With num_cuts 100 too | 9.1% (6.1) | 1.9% (0.8) |
| Difference | -1.7 points (2.1) | -1.5 points (1.5) |
| Held-out error, geometric mean ratio | 0.988 | 0.987 |
| Largest gain / largest loss of a problem | r_cpu 0.73 / r_baseballsalary 1.03 | c_ionosphere 0.88 / c_breastcancer 1.01 |
| Coverage of f, worst problem | 92.5% -> 93.6% | 96.6% -> 96.6% |
| CV time | 2x | 2x |

* The gain is in two datasets (r_cpu, c_ionosphere), plus about 1-2% in sim-step n = 250. On the median problem the ratio is 1.000; 8 of
  21 regression problems lose 0.5% to 3% (r_baseballsalary, r_ankara, r_parkinsonstotal, r_wine_red, r_ozone).
* Neither difference is larger than its standard error, and cross-validation picks the num_cuts value whose own best point is worse
  on held-out data in about half of the runs (53% regression, 40% classification), the same for small and large n: where the two
  settings are close, the noise of the out-of-fold error decides, as for the other hyperparameters.
* Coverage is unchanged.

Decision (maintainer, 2026-12-18): **the default stays `num_cuts_cvs = list(NULL)`**. The gain is concentrated in two problems and within one standard error, eight regression problems lose 0.5-3%, and CV takes twice the time, the same pattern for which alpha = 0.3 was kept out of the grid. `list(NULL, 100)` remains an option for skewed predictors.

## A drawn k, no sparse prior or k = 7 in the default grid? (2.4.0)

Question: should bartMachineCV's default grid also compare a drawn k (`sample_k_cvs = c(FALSE, TRUE)`), models without the sparse prior (`sparse_cvs = c(TRUE, FALSE)`)
or, for regression, k = 7? `sample_k_sparse.R` fitted all combinations on the 31 problems of `run.R`, 6 replicates or splits each (8,520 points, 5 folds and a final model
of 4 chains; on GitHub, `.github/workflows/cv-grid-study.yml`, run 52551662773, 2026-12-29). `sample_k_sparse_analyze.R` replays bartMachineCV; its output is in
`results_sample_k_sparse.txt`. The rule for a change was fixed in that script before the study was run: a loss smaller by more than two standard errors and by at least half a point, no
problem more than 3% worse, and no loss of coverage of f.

| Added to today's grid | CV time | Regression: loss, difference in points | Classification: loss, difference in points |
|---|---|---|---|
| Nothing (k 2, 3, 5; for classification k drawn) | 1x | 7.81 | 2.39 |
| k drawn (classification: k 0.5, 1, 2) | 1.3x (3.5x) | -0.15 (0.10) | -0.60 (0.48) |
| k 7 | 1.4x | -0.21 (0.17) | |
| No sparse prior | 1.9x | +0.03 (0.22) | -0.66 (0.59) |
| All | 3.3x (6.7x) | -0.51 (0.27) | +0.27 (0.39) |
| Only a drawn k instead | 0.3x | +2.53 (1.43), forest fires 24% worse | |

**No grid passes, so the default stays.** The largest gain for regression, half a point, costs 3.3 times the work and is within two standard errors. The coverage of f hardly changes. Without
cross-validation the loss for regression is 11.3 (k 2, 200 trees). The arguments remain for data where one of them is expected to matter.
