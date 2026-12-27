# Splits on subsets of a factor's levels

A split on a dummy separates one level of a factor from the others. `run.R` compares that with other ways (results in `results.csv`, flexBART's from the first run on the same data): simulations with factors of 10, 50 and 200 levels whose effects come in three groups,
are random, change the slope of a numeric predictor, or do not exist, and two real datasets. RMSE relative to dummies, geometric mean of 22 problems (4 data sets each), and seconds per fit with 50 trees and 4 chains:

| | RMSE | 200 levels, 5,000 records: groups / random / interaction | seconds |
|---|---|---|---|
| dummies | 1 | 1 / 1 / 1 | 0.18 |
| `factor_orders = 10` | 0.88 | 0.60 / 0.65 / 0.64 | 0.18 |
| **`factor_orders = 30`** | 0.87 | 0.58 / 0.59 / 0.58 | 0.18 |
| `factor_orders = 100` | 0.86 | 0.55 / 0.58 / 0.53 | 0.20 |
| flexBART 2.0.6 (subsets of levels) | 0.82 | 0.54 / 0.59 / 0.49 | 5.5 |
| levels in the order of their mean responses | 0.75 | 0.39 / 0.63 / 0.18 | 0.16 |
| levels in alphabetical order | 1.11 | 1.88 / 1.62 / 1.05 | 0.16 |

* Without a signal in the factor, orders cost nothing (0.97 to 1.07, flexBART 0.93 to 1.06).
* The order of the mean responses is the best with many levels and a strong signal, and 2% to 18% worse where the factor does not matter. It is not offered, since a prior that looks at the response is not a prior; users can make such a column themselves.
