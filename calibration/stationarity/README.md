# Does the C++ sampler draw from the right posterior?

`exact_check.R` enumerates every tree on a tiny problem, computes the posterior exactly with code that shares nothing with the
engine, and compares it with the frequencies in long chains, for every option that changes the Metropolis-Hastings steps
(missing data, interaction constraints, priors on the predictors, grids of cuts, `change_any_node`, and since 2.2.0 `sparse` and `sample_k`, whose priors are integrated out). All are consistent. The checks of 2.2.0 found two errors before they were released: rounding errors that grew without bound in an interweaving step for `k`, and the ratios of split probabilities below exp(-700) in `sparse`. Two
things to know when running it:

* The cells are correlated, so a single ratio well above 1 happens by chance: overlapping interaction constraints first gave 1.76,
  and with 40 runs of 600,000 draws 0.70 and 1.03. Repeat with other seeds and more draws before believing one.
* `probit with a sampled k` covers the default of binary classification, in which `k` also moves together with all leaf values, the latent responses integrated
  out (`Chain::move_level_and_scale`).
* It does find errors: the first version of `change_any_node`, which kept the split values of the nodes below the changed one, failed
  it. A split value must belong to a record of the node, and after the change it may not. See `Chain::carry_rule` for the fix.

`exact_check_sigsq.R` (2.3.0) does the same for models with two and three trees, each drawn given the others, and also checks the draws of
sigma^2 (decile cells and mean of its exact posterior), which `exact_check.R` never looks at. It passes (`../sigma_drift/`); a single
borderline cell is chance as above, so repeat with `SEED0` and more draws, e.g. `ONLY="three trees" TREES=3 SIGSQ_MU=0.07`.

`change_any_node_accuracy.R` measures what `change_any_node = TRUE` brings: the RMSE of 10-fold cross-validation relative to the default, 200
trees, four chains, three seeds.

| Data | `change_any_node` | and 70% change steps | 70% change steps only |
|---|---|---|---|
| ankara | 1.001 | 1.002 | 1.006 |
| boston | 1.003 | 1.006 | 1.005 |
| ozone | 1.001 | 1.000 | 0.999 |
| triazine | 1.001 | 0.999 | 1.000 |
| wine.red | 1.002 | 1.002 | 0.999 |

(`any_real.csv`.) Friedman data with 10 and 100 predictors and the baseball salaries showed no difference either. With 1,000
predictors, `change_any_node` with 70% change steps gave 0.964 (treemodel_high_p) and 0.963 (Friedman). It takes 6 to 33% more time.
It is therefore an option and off by default.
