# bartmachine

Bayesian additive regression trees (BART) for Rust: regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with credible and prediction intervals, the importance of variables, variable selection, partial dependence and more. A thin, safe
layer over the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine); a model with a seed is the same, bit for bit, in
every language that the engine has a package for.

```toml
[dependencies]
bartmachine = "2.3"
```

The build compiles the engine: it needs a C++17 compiler and nothing else.

```rust
use bartmachine::{Options, Table};

let table = Table::new().numbers("area", &area)?.factor("city", &city)?;
let model = Options::new().num_chains(4).seed(1).bart_machine(&table, &price)?;

let mean = model.predict(&new_homes)?;
let intervals = model.calc_prediction_intervals(&new_homes, 0.95, None)?;
model.bart_machine_save("homes.bart")?;      // read by R, Python, Julia, ... too
```

The [guide](https://docs.rs/bartmachine/latest/bartmachine/guide/index.html) goes through all of it; every example in it is a test.

Features: `openmp` (default; several threads if the compiler has OpenMP), `ndarray` (tables from arrays), `image` (plots as `image::RgbaImage`).

## Indexing

Every index the crate takes or returns counts from 0, as Rust does: posterior samples, trees, nodes (0 is the root) and their `left` daughters,
`split_feature` and other features, the leaves of `Model::leaves`, the fold labels of `Folds::FoldsVec` (0, 1, ..., k - 1), and the rows and chains
of the convergence diagnostics (`ConvergenceOptions::rows`, and `row`, `rows`, `chains_f` in its results), and `record_time` of the person-time
records of `WrapperModel::fit_results` and `WrapperModel::predict_recurrent` (the position in the grid `times` of `WrapperModel::summary_values`). Where R or
the C interface counts from 1 the crate converts. The depth of a node is a count, 0 at the root, not an index. "None", as the `left` and `split_feature` of a leaf, is NaN. The
printed text of the convergence diagnostics is R's, so it numbers rows from 1.

To cite: Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4). doi:10.18637/jss.v070.i04

MIT license.
