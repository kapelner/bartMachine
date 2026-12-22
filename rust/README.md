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
let model = Options::new().num_chains(4).seed(1).fit(&table, &price)?;
println!("{}", model.summary()?);   // R's print() of the model

let mean = model.predict(&new_homes)?;
let intervals = model.prediction_intervals(&new_homes, 0.95)?;
model.save("homes.bart")?;      // read by R, Python, Julia, ... too
```

## Tuning, and R's messages

```rust
use bartmachine::{CvOptions, Folds, Grid, Options, Search};

let options = Options::new().seed(1).verbose(true);          // prints what R prints, and its warnings to the standard error
let tuned = options.fit_cv(&table, &price, &CvOptions::new().num_trees_cvs([50, 200]).k_cvs([2.0, 3.0, 5.0]))?;    // R's bartMachineCV()
let mean = tuned.model.predict(&new_homes)?;                 // a model of all rows, like any other
println!("{:?}", tuned.cv_stats);                            // the settings tried, best first
let searched = options.fit_cv(&table, &price, &CvOptions::new().search(Search::Halving))?;    // or Random, Bayesopt; see searched.cv_trials

let cv = options.cross_validate(&table, &price, &Grid::new().k([2.0, 3.0, 5.0]), &Folds::Random(5))?;
println!("{:?} {:?}", cv.oos_error, cv.best);                // R's k_fold_cv() of every point: predictions, errors, the best
```

## Causal effects, survival, competing risks, recurrent events, hurdles

The models of bartMachine 2.3.0 that are built on the same forests, as R's `bart_machine_causal()`, `bart_machine_survival()`, ...:

```rust
use bartmachine::{AnyModel, Options, WrapperOptions};

let options = Options::new().num_chains(2).seed(1);
let causal = options.fit_causal(&covariates, &treatment, &y, &WrapperOptions::new())?;
let ate = &causal.summary()?["estimates"];                 // ATE, ATT, ATC by mean, sd, lower, upper
let survival = options.fit_survival(&covariates, &time, &event, &WrapperOptions::new().num_time_points(8))?;
let curves = survival.event_curves(&new_rows, None, 0.95)?; // curves["survival_mean"], curves["rmst"], ...
survival.save("survival.bart")?;                           // version 3 of the model file, which R reads too
if let AnyModel::Wrapper(model) = bartmachine::load("survival.bart")? { assert_eq!(model.kind().name(), "survival"); }
```

Also `fit_competing_risks`, `fit_recurrent` and `fit_hurdle`. Three or more classes: `options.fit_classes(&table, &labels)` gives an
`AnyModel::Multiclass` as R's `bartMachine()` does, and `fit_multiclass` takes `MulticlassOptions` (the probit with independent utilities by
default, the correlated probit, or sequential models). `Model::save_version(path, 1)` writes a plain model for readers of bartMachine 2.2.

The [guide](https://docs.rs/bartmachine/latest/bartmachine/guide/index.html) goes through all of it; every example in it is a test. The
[vignette](docs/vignette.md) is the counterpart of R's, with the same numbers; its code is a test too.

Features: `openmp` (default; several threads if the compiler has OpenMP), `ndarray` (tables from arrays), `image` (plots as `image::RgbaImage`).

To cite: Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4). doi:10.18637/jss.v070.i04

MIT license.

## Indexing

Every index the crate takes or returns counts from 0, as Rust does: posterior samples, trees, nodes (0 is the root) and their `left` daughters,
`split_feature` and other features, the leaves of `Model::leaves`, the fold labels of `Folds::Given` (0, 1, ..., k - 1), and the rows and chains
of the convergence diagnostics (`ConvergenceOptions::rows`, and `row`, `rows`, `chains_f` in its results), and `record_time` of the person-time
records of `WrapperModel::fit_results` and `WrapperModel::recurrent` (the position in the grid `times` of `WrapperModel::summary`). Where R or
the C interface counts from 1 the crate converts. The depth of a node is a count, 0 at the root, not an index. "None", as the `left` and `split_feature` of a leaf, is NaN. The
printed text of the convergence diagnostics is R's, so it numbers rows from 1.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.
