# BartMachine.jl

Bayesian additive regression trees (BART) for Julia: regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with credible and prediction intervals, the importance of variables, variable selection, partial dependence and more.

The package is a thin layer over the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine): everything is computed by the
same code as in R, and a model with a seed is the same, bit for bit, in every language that the engine has a package for.

```julia
using BartMachine

model = bart_machine(X, y; seed = 1, num_chains = 4)    # X: a DataFrame, any table of Tables.jl, or a matrix
predict(model, X_new)
calc_prediction_intervals(model, X_new)
bart_machine_save(model, "model.bart")                     # read by R, Python, Rust, ... too
```

## Installing

```julia
using Pkg
Pkg.add("BartMachine")
```

The engine comes compiled, for every platform that Julia runs on, in the package `bartmachine_jll`; there is nothing to compile. To use a library that
you built yourself, set the environment variable `BARTMACHINE_LIBRARY` to its path before loading the package.

## What BART is

BART (Chipman, George and McCulloch 2010) models a response as a sum of many small regression trees plus noise. A prior keeps each tree small, so
that no single tree explains much, and a Markov chain Monte Carlo sampler draws sums of trees from their posterior distribution. Each draw is a whole
model: their average is the prediction, and their spread says how uncertain it is. So BART gives credible intervals for the mean response and
prediction intervals for new responses without further work, finds interactions and nonlinear effects by itself, and needs little tuning. For two
classes, the same sum of trees models the probability through a probit link.

## Citing

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*, 70(4),
1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)

The method: Chipman, H. A., George, E. I. and McCulloch, R. E. (2010). BART: Bayesian additive regression trees. *The Annals of Applied Statistics*,
4(1), 266-298. Variable selection: Bleich, J., Kapelner, A., George, E. I. and Jensen, S. T. (2014). *The Annals of Applied Statistics*, 8(3),
1750-1781. Missing data: Kapelner, A. and Bleich, J. (2015). *Canadian Journal of Statistics*, 43(2), 224-239.
