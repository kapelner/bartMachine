# bartmachine

Bayesian additive regression trees (BART) for Rust: regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with credible and prediction intervals, the importance of variables, variable selection, partial dependence and more. A thin, safe
layer over the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine); a model with a seed is the same, bit for bit, in
every language that the engine has a package for.

```toml
[dependencies]
bartmachine = "0.1"
```

The build compiles the engine: it needs a C++17 compiler and nothing else.

```rust
use bartmachine::{Options, Table};

let table = Table::new().numbers("area", &area)?.factor("city", &city)?;
let model = Options::new().num_chains(4).seed(1).fit(&table, &price)?;

let mean = model.predict(&new_homes)?;
let intervals = model.prediction_intervals(&new_homes, 0.95)?;
model.save("homes.bart")?;      // read by R, Python, Julia, ... too
```

The [guide](https://docs.rs/bartmachine/latest/bartmachine/guide/index.html) goes through all of it; every example in it is a test.

Features: `openmp` (default; several threads if the compiler has OpenMP), `ndarray` (tables from arrays), `image` (plots as `image::RgbaImage`).

To cite: Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4). doi:10.18637/jss.v070.i04

MIT license.
