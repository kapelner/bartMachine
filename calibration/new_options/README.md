# Would the new options of 2.2.0 be better defaults?

`run.R` on the 35 problems of `calibration/sample_k/`; output in `results.txt`, numbers in `results.csv`. Held-out error relative to the defaults, geometric mean over problems (95% interval), 200 trees:

| | regression, real (10) | regression, simulated (11) | classification, real (6) | classification, simulated (8) | time |
|---|---|---|---|---|---|
| `num_warm_start = 5` | 1.01 (0.96-1.08) | 1.00 (0.99-1.01) | 1.00 (0.99-1.02) | 1.00 (1.00-1.00) | 2.1 |
| `sample_k = TRUE` | 1.00 (0.98-1.02) | 0.99 (0.98-1.00) | 0.83 (0.74-0.93) | 1.00 (1.00-1.01) | 1.0 |
| `sparse = TRUE` | 0.97 (0.91-1.03) | 0.93 (0.88-0.98) | 0.96 (0.91-1.00) | 0.99 (0.98-0.99) | 1.0 |
| all three | 1.01 (0.91-1.11) | 0.91 (0.85-0.97) | 0.81 (0.71-0.93) | 0.99 (0.98-0.99) | 2.1 |

* Coverage does not change (95% prediction intervals 0.93 to 0.94 on real data and 0.94 to 0.96 in simulations with any of them), and `sparse` makes them 2% to 8% narrower in simulations.
* `sparse` is never more than 4% worse than the defaults on any problem, `sample_k` 7%, `num_warm_start` 30% and all three 41%, so the last two are for data that need them.
* So `sparse = TRUE`, and `sample_k = TRUE` for classification, are the candidates for defaults in a later version.
