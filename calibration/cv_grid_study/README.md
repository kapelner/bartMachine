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
