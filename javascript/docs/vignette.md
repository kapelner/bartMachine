# The vignette: bartMachine in JavaScript
<!-- Generated from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit the source, not this file. -->

This is the counterpart in JavaScript of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression
Trees* (Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought
up to date with version 2.3.0). Please cite that article. It has the same sections, data, settings and seeds, with the code, outputs and figures of
the package `bartmachine`.

It is made from `docs/vignette.src.md` (edit that file, not this one) by `node scripts/build_vignette.mjs`, which runs every JavaScript block in order, in one module. The figures
are the package's own, rendered by the engine into PNG files. The output under a block is what it printed, and `scripts/check_vignette.py` compares
every number with the same number printed by R's vignette (`bindings/vignette/r_outputs.txt` in the repository), to the digits that R prints: the
engine is the same, so the numbers are the same.

The overview of BART (the model, its priors, the posterior and classification) and the appendix on the Metropolis-Hastings steps do not depend on the
language: they are in [vignette_theory.md](vignette_theory.md), copied from R's vignette with its mathematics. Read its first part, "Overview of
BART", before the features below; its second part, "Sampling to Modify Tree Structure", is the appendix.

Where the package has no counterpart of an R function, this page says so; where a few lines of JavaScript make one, they are shown. Left out, as they
concern R alone: the changes since the original publication, backwards compatibility with the Java versions of bartMachine, and the interoperability
with other R packages and with AI assistants. The calibration study of R's vignette, which compares bartMachine with other R packages, is in the
repository's `calibration-report.md` (see *Calibration and other packages*).

# Introduction

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. bartMachine was written for R; its engine is in C++, and this
package calls the same engine from JavaScript. Models are built, and everything computed from them, by the same code as in R: a model with a seed and
a number of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and prediction intervals, plots
for checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014), informed
priors on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).

`bartmachine` puts that engine into Node as a compiled addon, and into browsers as WebAssembly, with one API. Data are objects of columns, arrays of
records or rows of numbers; a column of strings is a factor, and `null`, `undefined` and `NaN` are missing values. Every call that computes returns a
promise and runs on a thread of Node's pool, so JavaScript goes on meanwhile.

```
npm install bartmachine        # once the package is on npm
```


# How bartMachine works

## Speed improvements and parallelization

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options decide this:

- `numChains`, the number of chains. Each runs its own burn-in of `numBurnIn` iterations and then draws `numSamples / numChains` (rounded up)
  posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is a chain per core unless `num_chains`
  is set.
- `numThreads`, the number of threads of the engine (by default the number of processors in Node, one thread in a browser), an option of every call
  that computes. It does not change any result: with a `seed` and `numChains`, a model is the same for every number of threads and on every machine.

R's `mem_cache_for_speed` is not an option of the engine, which no longer needs it. A machine that runs several programs with bartMachine at once
should give each of them a thread or two.

## Missing data in bartMachine

R's vignette describes here how the engine incorporates missing values into the trees, by Missing Incorporated in Attributes (Twala, Jones and Hand
2008): a splitting rule also sends the missing values of its predictor to the left or to the right, or splits on whether the value is missing, and
indicators of missingness can be added as predictors. *Incorporating missing data* below shows it.

## Variable selection by permutation

R's vignette also describes here the selection of variables by permutation (Bleich et al. 2014), which compares the inclusion proportions of the
predictors with their null distribution from models of permuted responses. *Selecting variables* below shows it, with its three rules.

# Fitting and checking a regression model

We illustrate the package with real and simulated data, first for regression.

## Computing parameters

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
`numChains: 4` where R leaves it to the number of cores, and the seeds that R gives. The models whose summary is printed, and those whose predictions
are checked with models of folds, instead have a chain per thread on four threads (`numThreads: 4`), which is the same model, as R's summary mentions
the chains only when they were set, and the models of the folds have one chain only when they were not.

An `AbortSignal` (`signal`) stops any long call, and `onProgress` can report on it or stop it. Models are freed by the garbage collector, or at once
by `free()`.

The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that
every language reads the same numbers); those that R simulates were drawn there with R's random numbers, which no other language has. JavaScript has
no reader of CSV files of its own, so the first block has a short one, `readCsv`, with the other helpers of this document. A column whose values are
all numbers is numeric; the others are factors, columns of strings; an empty field is `null`, a missing value.

The following sections use a dataset of n = 201 automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's `na.omit()` does, and separate the predictors
from the response.


<!-- helper -->
```js
import { readFileSync, writeFileSync, existsSync, mkdirSync, mkdtempSync, readdirSync, renameSync, statSync, unlinkSync } from "node:fs";
import { createHash } from "node:crypto";
import { tmpdir } from "node:os";
import { join } from "node:path";
import * as bm from "bartmachine";

const DATA = "../../bindings/vignette/data";   // from javascript/docs

// A CSV file as an object of columns. A column is numeric if every value that is not empty is a number; empty values are missing (null).
function readCsv(file) {
  const rows = readFileSync(file, "utf8").trim().split(/\r?\n/).map((line) =>
    (line + ",").match(/("(?:[^"]|"")*"|[^,]*),/g).map((field) => field.slice(0, -1)).map((f) => (f.startsWith('"') ? f.slice(1, -1).replaceAll('""', '"') : f)));
  const [names, ...records] = rows;
  const data = {};
  names.forEach((name, j) => {
    const values = records.map((r) => (r[j] === "" ? null : r[j]));
    const numeric = values.every((v) => v === null || Number.isFinite(Number(v)));
    data[name] = numeric ? values.map((v) => (v === null ? null : Number(v))) : values;
  });
  return data;
}
const numRows = (d) => Object.values(d)[0].length;
const rows = (d, which) => Object.fromEntries(Object.entries(d).map(([name, v]) => [name, which.map((i) => v[i])]));
const without = (d, ...names) => Object.fromEntries(Object.entries(d).filter(([name]) => !names.includes(name)));
const range = (a, b) => Array.from({ length: b - a }, (_, i) => a + i);
// the rows without missing values (R's na.omit())
const complete = (d) => rows(d, range(0, numRows(d)).filter((i) => Object.values(d).every((v) => v[i] !== null)));
const round = (v, digits) => (Array.isArray(v) || ArrayBuffer.isView(v) ? Array.from(v, (x) => round(x, digits)) : Math.round(v * 10 ** digits) / 10 ** digits);
const mean = (v) => v.reduce((a, b) => a + b, 0) / v.length;
// the engine's sums and means, R's bit for bit (internal to the package, as Python's bartmachine._core.reduce)
const engineReduce = bm.default[Symbol.for("bartmachine.internal")].reduce;
const rmse = (yHat, y) => bm.regressionErrors(y, yHat).rmse; // by the engine, as R's
// R's quantile(), type 7
function quantile(values, p) {
  const v = values.filter((x) => x !== null).sort((a, b) => a - b);
  const h = (v.length - 1) * p, lo = Math.floor(h);
  return v[lo] + (h - lo) * ((v[Math.min(lo + 1, v.length - 1)] ?? v[lo]) - v[lo]);
}

// The numbers that scripts/check_vignette.py compares with R's, by the line of the block of R's vignette
const NUMBERS = {};
const check = (line, values) => {
  for (const [name, v] of Object.entries(values)) {
    (NUMBERS[line] ??= {})[name] = typeof v === "number" || typeof v === "boolean" ? [Number(v)] : Array.from(v, (x) => (typeof x === "string" ? x : Number(x)));
  }
};
```

```js
const automobile = complete(readCsv(`${DATA}/automobile.csv`));
let y = automobile.log_price;
let X = without(automobile, "log_price");
console.log(bm.engineVersion(), Object.keys(X).length, "columns,", y.length, "rows");
```

```
2.4.0 24 columns, 160 rows
```

After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as in R. (The package takes the levels of a
column of strings from the values it has.)

## Model building

The default hyperparameters follow Chipman, George and McCulloch (2010): m = 50 trees, α = 0.95, β = 2, k = 2, q = 0.9, ν = 3, and GROW / PRUNE /
CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally important *a
priori*. A default model (`bm.defaultOptions()` lists the options with their defaults):

```js
let bartMachine = await bm.bartMachine(X, y, { seed: 1, numThreads: 4 });
console.log(bartMachine.numTrees, "trees,", bartMachine.numSamples, "draws,", bartMachine.features.length, "features");
```

```
50 trees, 1000 draws, 41 features
```

The model is for regression because the response is numbers. `model.summary()` gives R's summary of a model (what R prints for `bart_machine`), line
for line.

<!-- helper -->
```js
// R's print(model), by the engine
function summary(model, line, probRuleClass = 0.5) {
  const text = model.summary({ probRuleClass });
  check(line, { summary: text.replace(/\n+$/, "").split("\n") });
  console.log(text);
}
```

```js
summary(bartMachine, 634);
```

```
bartMachine v2.4.0 for regression

training data size: n = 160 and p = 41 
built in 0 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 0.014 
avg sigsq estimate after burn-in: 0.00756 
split R-hat for f(x), largest of 50 training rows: 1.401 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
sampling error of the mean prediction: 0.00075 of the variance of y (4 chains) 

in-sample statistics:
 L1 = 7.99 
 L2 = 0.64 
 rmse = 0.06 
 Pseudo-Rsq = 0.9792
p-val for shapiro-wilk test of normality of residuals: 0.03686 
p-val for zero-mean noise: 0.98717 

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


```

Line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to build
the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of σ² is based, line 7
the model's estimate of σ², the average of its draws, and line 8 the largest split R̂ of f(x) at 50 training rows across the four chains: values above
1.01 suggest that the chains have not converged to the same distribution (see *Multiple chains* below). Then come in-sample statistics and tests of
the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for caution with what
relies on the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. `bm.kFoldCv` gives the out-of-fold predictions of k-fold cross-validation; R's `k_fold_cv`
adds the errors, which `bm.regressionErrors` computes as R does. The folds are drawn from the seed, as in R. For regression, the models of the folds
have one chain each, as in R:

<!-- helper -->
```js
// L1, L2, RMSE and pseudo-R^2, by the engine as R's
const errors = (y, yHat) => bm.regressionErrors(y, yHat);
```

```js
let cv = await bm.kFoldCv(X, y, {}, { kFolds: 10, seed: 1, numChains: 1 });
let oos = errors(y, cv.predictions.column(0));
check(690, { y_hat: cv.predictions.column(0), ...oos });
console.log(round(cv.predictions.column(0).slice(0, 7), 6));
console.log(Object.fromEntries(Object.entries(oos).map(([name, v]) => [name, round(v, 7)])));
```

```
[
  9.368162, 9.821278,
  9.844347, 9.904186,
  9.633653, 9.653557,
   9.82217
]
{
  L1_err: 15.7880918,
  L2_err: 2.6568461,
  rmse: 0.1288615,
  PseudoRsq: 0.9141678
}
```

The pseudo-R² is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller). Folds can also
be given, as `folds`, a fold number per row, to keep related rows together or to compare models on the same folds.

How does the number of trees m change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to 5,000
and 200 random splits of the data, which takes about an hour on ten cores. The package has the same function, `bm.rmseByNumTrees`; this page runs it
with its defaults (up to 200 trees, 4 replicates) and R's settings for these models:

```js
mkdirSync("images", { recursive: true });
const rmses = await bm.rmseByNumTrees(X, y, undefined, { seed: 1, numChains: 4 });
await rmses.figure().save("images/rmse_by_num_trees.png");
```

![RMSE by number of trees](images/rmse_by_num_trees.png)

In R's figure the error falls quickly up to about m = 50 and only slowly after that: with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default m ∈ {50, 200}, k ∈ {2, 3, 5} and (ν, q) ∈ {(3, 0.90), (3, 0.99), (10, 0.75)}. `bm.kFoldCv` takes the points of the grid; the rest is a few
lines. The grid has R's order, in which m changes fastest, as ties go to the first point. The models of the folds have one chain, the final model
four. Points that differ only in (ν, q) share the models of their folds, whose draws are reweighted by the ratio of the priors of σ², as in R:

<!-- helper -->
```js
const NU_Q = [[3, 0.9], [3, 0.99], [10, 0.75]];

async function cvModel(X, y, { kCvs = [2, 3, 5], numTreesCvs = [50, 200], alphaCvs = [0.95], seed = 1, ...options } = {}) {
  const points = alphaCvs.flatMap((alpha) => kCvs.flatMap((k) => NU_Q.flatMap(([nu, q]) => numTreesCvs.map((numTrees) => ({ numTrees, nu, q, k, alpha })))));
  const cv = await bm.kFoldCv(X, y, points, { kFolds: 5, seed, numChains: 1, ...options });
  const oosErrors = points.map((_, j) => rmse(cv.predictions.column(j), y));
  const best = oosErrors.indexOf(Math.min(...oosErrors));
  const cvStats = points.map((point, j) => ({ ...point, oosError: oosErrors[j] })).sort((a, b) => a.oosError - b.oosError);
  const model = await bm.bartMachine(X, y, { seed, numThreads: 4, ...points[best], ...options });
  return { model, best: points[best], cvStats };
}
```

```js
let { model: bartMachineCv, best } = await cvModel(X, y);
check(776, { k: best.k, nu: best.nu, q: best.q, num_trees: best.numTrees });
console.log(best);
```

```
{ numTrees: 200, nu: 3, q: 0.99, k: 2, alpha: 0.95 }
```

The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):

```js
cv = await bm.kFoldCv(X, y, {}, { kFolds: 10, seed: 1, numChains: 1, k: 2, nu: 3, q: 0.99, numTrees: 200 });
check(800, errors(y, cv.predictions.column(0)));
console.log(Object.fromEntries(Object.entries(errors(y, cv.predictions.column(0))).map(([name, v]) => [name, round(v, 7)])));
```

```
{
  L1_err: 15.1241,
  L2_err: 2.3842899,
  rmse: 0.122073,
  PseudoRsq: 0.922973
}
```

The hyperparameter α of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5, which
favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of α shows that the default wins:

```js
const { cvStats: cvStatsAlpha } = await cvModel(X, y, { alphaCvs: [0.5, 0.95] });
const lowest = [0.5, 0.95].map((alpha) => Math.min(...cvStatsAlpha.filter((s) => s.alpha === alpha).map((s) => s.oosError)));
check(815, { min_oos_error: lowest });
console.log({ "0.5": round(lowest[0], 7), "0.95": round(lowest[1], 7) });
```

```
{ '0.5': 0.136275, '0.95': 0.1283312 }
```

R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = TRUE` draws k along with the trees, so that one model averages over it. The package has the option `sampleK`, and `bm.bartMachineCV` has
the searches.

Predictions are made with `predict`. For the first seven automobiles:

```js
const first7 = await bartMachineCv.predict(rows(X, range(0, 7)));
check(886, { y_hat: first7 });
console.log(round(first7, 6));
```

```
[
  9.487417,  9.773217,
  9.801512, 10.050428,
  9.673369,  9.693852,
   9.90826
]
```

## Assumption checking

BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The package has a check for each assumption about the noise, with R's names: `checkAssumptionErrorNormality`,
`checkAssumptionHomoskedasticity` and `checkAssumptionIndependence`. For the sampler see *Convergence of the sampler* below. This section takes the
three in turn on the model of the automobile data. (Whether a linear model would have been enough is a question about the linear model, not an
assumption of BART: see *Is a linear model enough?*, in *Tests*.)

### Mean-zero and normal noise

`checkAssumptionErrorNormality` tests the residuals in two ways: the Shapiro-Wilk test of normality, and the t-test of a mean of zero, which is the
one in the model's summary. Its result has the tests and, as `figure`, the normal QQ-plot of the residuals, which the engine draws. Here it is saved
as a PNG file beside this page (in `docs/images`). The helper before the check only gathers the numbers for the comparison with R's vignette.

<!-- helper -->
```js
// the numbers of the tests of a check, row by row, without the degrees of freedom of the tests that have none
const tableRows = (checked) => checked.table.flatMap((t) => [t.statistic, t.df ?? NaN, t.p_value, t.n].filter((v) => !Number.isNaN(v)));
const signif7 = (v) => Number(v.toPrecision(7));
const showTests = (checked) => console.table(checked.table.map((t) => ({ ...t, statistic: signif7(t.statistic), p_value: signif7(t.p_value) })));
```

```js
const normality = bartMachineCv.checkAssumptionErrorNormality();
check(917, { table: tableRows(normality) });
showTests(normality);
await normality.figure.save("images/residuals_qq.png", { width: 800, height: 600 });
```

```
┌─────────┬────────────────────┬─────────────┬────────────┬─────┐
│ (index) │ test               │ statistic   │ p_value    │ n   │
├─────────┼────────────────────┼─────────────┼────────────┼─────┤
│ 0       │ 'shapiro_wilk'     │ 0.9831605   │ 0.04885482 │ 160 │
│ 1       │ 't_test_mean_zero' │ -0.02000836 │ 0.9840618  │ 160 │
└─────────┴────────────────────┴─────────────┴────────────┴─────┘
```

![Normal QQ-plot of the residuals](images/residuals_qq.png)

The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's `qqline` does.

### Constant variance

`checkAssumptionHomoskedasticity` takes the training data, which a model does not keep, and tests in three ways whether the noise has the same
variance everywhere. Its figure shows the residuals against the fitted values:

```js
const variance = await bartMachineCv.checkAssumptionHomoskedasticity(X, { seed: 1 });
check(977, { table: tableRows(variance) });
showTests(variance);
await variance.figure.save("images/residuals_vs_fitted.png", { width: 800, height: 600 });
```

```
┌─────────┬─────────────────┬───────────┬─────┬────────────┬─────┐
│ (index) │ test            │ statistic │ df  │ p_value    │ n   │
├─────────┼─────────────────┼───────────┼─────┼────────────┼─────┤
│ 0       │ 'breusch_pagan' │ 45.58032  │ 33  │ 0.07127775 │ 160 │
│ 1       │ 'white'         │ 1.153766  │ 2   │ 0.5616464  │ 160 │
│ 2       │ 'bart'          │ 0.2003305 │ NaN │ 0.4901961  │ 160 │
└─────────┴─────────────────┴───────────┴─────┴────────────┴─────┘
```

![Residuals against the fitted values](images/residuals_vs_fitted.png)

`df` is the number of linearly independent predictors after the factors are made dummies for the first test, and 2 for the second. The spread of the
residuals should not change with the fitted values, and here it does not visibly. A plot shows a fan plainly, but not every kind of non-constant
variance. The three tests each look for a different kind:

- `breusch_pagan`, Koenker's (1981) studentized form of the Breusch-Pagan test: nR² of the least-squares regression of the squared residuals on the
  predictors, which has a χ² distribution with as many degrees of freedom as linearly independent predictors under constant variance. It sees variance
  that changes linearly with the predictors, and is robust to non-normal noise.
- `white`, the special form of White's (1980) test: the same with the fitted values and their squares in place of the predictors. It sees variance
  that follows the mean, as a fan does.
- `bart`, a permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-R², with the same model fitted to
  permuted squared residuals, as the test of all covariates does (see *Does a variable matter?*). It sees variance that depends on the predictors in
  any way, also on a predictor that is not in the mean, at the cost of `numPermutations` short fits.

On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.

The tests use the model's in-sample residuals. Residuals of models of the other folds, `residuals: "out_of_fold"`, seem the better choice, as those in
the sample are shrunk toward zero, but a study of the error rates (`calibration/heteroskedasticity/` in the repository) showed the opposite: under
constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of
the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not.
The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find
variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.

| Standard deviation of the noise | Rows | Breusch-Pagan | White | BART |
|---|---|---|---|---|
| constant (should be about 5%), in-sample residuals | 200 | 5.5% | 5.0% | 4.0% |
| | 500 | 3.0% | 4.0% | 2.5% |
| constant, out-of-fold residuals | 200 | 9.5% | 8.0% | 12.5% |
| | 500 | 5.0% | 6.0% | 5.5% |
| a fan, `0.05 + 2.5 * x1^2` | 200 | 100% | 99% | 90% |
| | 500 | 100% | 100% | 100% |
| linear in `x1`, `0.5 + x1` | 200 | 97% | 87% | 47% |
| | 500 | 100% | 100% | 61% |
| U-shaped in `x1`, `0.2 + 2 * abs(x1 - 0.5)` | 200 | 10% | 74% | 59% |
| | 500 | 8% | 98% | 89% |
| U-shaped in `x3`, which is not in the mean, `0.2 + 2 * abs(x3 - 0.5)` | 200 | 10% | 4% | 69% |
| | 500 | 7% | 4% | 89% |

These are the shares of rejections at the 5% level. The mean of these data is 5x₁ + 3x₂ with x₁, x₂, x₃ uniform, the models have the default settings
and one chain, and the BART test has 39 permutations. There were 200 data sets for each n under constant variance, and 100 for each design and n
otherwise; the other designs have in-sample residuals.

Choosing `heteroskedastic: true` because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when n is small. Since the heteroskedastic model contains the model with one σ², fitting it whenever prediction intervals matter is
a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.

### Independence of the rows

BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. `checkAssumptionIndependence` takes three kinds, each with a value per training row:

- `order`, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the
  Durbin-Watson statistic (Durbin and Watson 1950);
- `groups`, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The statistic is
  the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups;
- `coordinates`, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).

For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
(`calibration/independence/` in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
out.

R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The package draws nothing here: `checkAssumptionIndependence` gives the tests and the residuals.

The automobile data have no order, but cars of the same body style could share something that the predictors miss:

```js
const byBodyStyle = await bartMachineCv.checkAssumptionIndependence({ groups: X.body_style, seed: 1 });
check(1115, { table: tableRows(byBodyStyle) });
showTests(byBodyStyle);
```

```
┌─────────┬───────────────┬───────────┬──────────────┬─────┬─────────┬─────┐
│ (index) │ test          │ structure │ statistic    │ df  │ p_value │ n   │
├─────────┼───────────────┼───────────┼──────────────┼─────┼─────────┼─────┤
│ 0       │ 'groups'      │ 'groups'  │ -0.000748279 │ NaN │ 0.39    │ 160 │
│ 1       │ 'bart_groups' │ 'groups'  │ 0.01926588   │ NaN │ 0.575   │ 160 │
└─────────┴───────────────┴───────────┴──────────────┴─────┴─────────┴─────┘
```

There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:

```js
const schools = readCsv(`${DATA}/independence_groups.csv`);
const students = await bm.bartMachine(without(schools, "school", "score"), schools.score, { seed: 7, numChains: 1 });
const bySchool = await students.checkAssumptionIndependence({ groups: schools.school, seed: 7 });
check(1129, { table: tableRows(bySchool) });
showTests(bySchool);
```

```
┌─────────┬───────────────┬───────────┬───────────┬─────┬─────────┬─────┐
│ (index) │ test          │ structure │ statistic │ df  │ p_value │ n   │
├─────────┼───────────────┼───────────┼───────────┼─────┼─────────┼─────┤
│ 0       │ 'groups'      │ 'groups'  │ 0.7593042 │ NaN │ 0.005   │ 300 │
│ 1       │ 'bart_groups' │ 'groups'  │ 0.7672892 │ NaN │ 0.025   │ 300 │
└─────────┴───────────────┴───────────┴───────────┴─────┴─────────┴─────┘
```

Both tests reject, each with the smallest p value its permutations allow. The remedy is a random intercept for each school (`randomIntercepts`), which
needs the school as a column of the training data. On every fifth student, held out, it predicts much better:

```js
const training = rows(schools, range(0, 300).filter((i) => i % 5 !== 4)), newStudents = rows(schools, range(0, 300).filter((i) => i % 5 === 4));
const plainS = await bm.bartMachine(without(training, "school", "score"), training.score, { seed: 7, numChains: 1 });
const interceptS = await bm.bartMachineExtended(without(training, "score"), training.score, { randomIntercepts: "school", seed: 7, numChains: 1 });
const heldOutRmse = [
  rmse(await plainS.predict(without(newStudents, "school", "score")), newStudents.score),
  rmse((await interceptS.predict(without(newStudents, "score"))).mean, newStudents.score),
];
check(1151, { rmse: heldOutRmse });
console.log(`out-of-sample RMSE: plain ${heldOutRmse[0].toFixed(3)}, random intercepts ${heldOutRmse[1].toFixed(3)}`);
```

```
out-of-sample RMSE: plain 2.616, random intercepts 1.234
```

The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:

```js
const readings = readCsv(`${DATA}/independence_order.csv`);
const dayModel = await bm.bartMachine(without(readings, "ozone"), readings.ozone, { seed: 8, numChains: 1 });
const byDay = await dayModel.checkAssumptionIndependence({ order: range(1, 201), seed: 8 });
check(1172, { table: tableRows(byDay) });
showTests(byDay);
```

```
┌─────────┬─────────────────┬───────────┬───────────┬─────┬──────────────┬─────┐
│ (index) │ test            │ structure │ statistic │ df  │ p_value      │ n   │
├─────────┼─────────────────┼───────────┼───────────┼─────┼──────────────┼─────┤
│ 0       │ 'ljung_box'     │ 'order'   │ 101.7917  │ 10  │ 2.385169e-17 │ 200 │
│ 1       │ 'durbin_watson' │ 'order'   │ 1.091336  │ NaN │ 0.005        │ 200 │
│ 2       │ 'bart_order'    │ 'order'   │ 0.4101098 │ NaN │ 0.025        │ 200 │
└─────────┴─────────────────┴───────────┴───────────┴─────┴──────────────┴─────┘
```

And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:

```js
const landPlots = readCsv(`${DATA}/independence_coordinates.csv`);
const land = await bm.bartMachine(without(landPlots, "east", "north", "yield"), landPlots.yield, { seed: 8, numChains: 1 });
const byPlace = await land.checkAssumptionIndependence({ coordinates: landPlots.east.map((east, i) => [east, landPlots.north[i]]), seed: 8 });
check(1187, { table: tableRows(byPlace) });
showTests(byPlace);
```

```
┌─────────┬────────────────────┬───────────────┬───────────┬─────┬─────────┬─────┐
│ (index) │ test               │ structure     │ statistic │ df  │ p_value │ n   │
├─────────┼────────────────────┼───────────────┼───────────┼─────┼─────────┼─────┤
│ 0       │ 'morans_i'         │ 'coordinates' │ 0.39042   │ NaN │ 0.005   │ 200 │
│ 1       │ 'bart_coordinates' │ 'coordinates' │ 0.5680455 │ NaN │ 0.025   │ 200 │
└─────────┴────────────────────┴───────────────┴───────────┴─────┴─────────┴─────┘
```

Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
a drift or a surface; bartMachine has no model of autocorrelated noise.


## Convergence of the sampler

BART also needs its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots; `bm.plots.plotConvergenceDiagnostics` draws them
in one figure: the draws of σ² by iteration (the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band),
the share of accepted Metropolis-Hastings proposals in each iteration (a color per chain), and the average number of nodes and the average depth of
the trees in each kept draw:

```js
await bm.plots.plotConvergenceDiagnostics(bartMachineCv).save("images/convergence_diagnostics.png", { width: 1200, height: 840 });
```

![Convergence diagnostics](images/convergence_diagnostics.png)

Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.

### Multiple chains

`numChains` sets the number of chains. Each has its own burn-in of `numBurnIn` iterations and draws `numSamples / numChains` (rounded up) samples,
which are pooled. With `dispersedStarts`, each chain starts from trees drawn from the tree prior instead of from stumps, so that the chains start in
different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al. (2024) show that the
number of iterations the BART sampler needs to reach the region of high posterior probability grows with n, and that splitting a fixed budget of draws
among several chains lowers the RMSE and improves the coverage of credible intervals.

We illustrate with the Friedman function (equation (6) below) with n = 500 and p = 10 predictors, five of which are noise. `convergence()` gives the
rank-normalized split R̂ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the draws of σ²:

```js
const friedman = readCsv(`${DATA}/friedman_chains.csv`);
const yFr = friedman.y, XFr = without(friedman, "y");
const bartMachineFr = await bm.bartMachine(XFr, yFr, { numChains: 4, dispersedStarts: true, seed: 1 });
let c = bartMachineFr.convergence();
check(1317, { sigsq_rhat: c.rhat, sigsq_ess_bulk: c.essBulk, sigsq_ess_tail: c.essTail });
console.log(`${bartMachineFr.samplerRecord().numChains} chains of ${bartMachineFr.numSamples / 4} post burn-in draws each`);
console.log(`sigsq  R-hat ${c.rhat.toFixed(3)}  ESS bulk ${c.essBulk.toFixed(0)}  ESS tail ${c.essTail.toFixed(0)}`);
```

```
4 chains of 250 post burn-in draws each
sigsq  R-hat 1.177  ESS bulk 16  ESS tail 42
```

`bartMachineConvergenceDiagnostics()`, R's `bart_machine_convergence_diagnostics`, computes the same for the number of leaves of the sum of trees in
each iteration and for the posterior draws of f(x) at 50 evenly spaced training rows (from the training data, which a model does not keep), and for
each quantity the largest Geweke |z| over the chains, a within-chain test that compares the mean of the first 10% of a chain's draws with the mean of
its last 50%, and so works even with a single chain. Its text is R's `print()` of them:

```js
const diagnosticsFr = await bartMachineFr.bartMachineConvergenceDiagnostics(XFr);
const quantityFr = Array.from(diagnosticsFr.results.quantity);
const leavesFr = quantityFr.indexOf(2);
check(1317, {
  num_leaves: ["rhat", "ess_bulk", "ess_tail"].map((name) => diagnosticsFr.results[name][leavesFr]),
  f_x_max_rhat: Math.max(...quantityFr.flatMap((q, i) => (q === 3 ? [diagnosticsFr.results.rhat[i]] : []))),
});
console.log(String(diagnosticsFr));
```

```
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, started from trees drawn from the prior
  sigsq        R-hat   1.177  ESS bulk      16  ESS tail      42  Geweke max|z| 10.60  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.288  ESS bulk      11  ESS tail      50  Geweke max|z|  5.59  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 50 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.314, max 1.790;  ESS bulk: min 6;  ESS tail: min 14
    50 of 50 rows with R-hat > 1.01: 480 (1.790), 21 (1.766), 235 (1.723), 327 (1.720), 32 (1.574), 469 (1.544), 276 (1.521), 72 (1.511), 11 (1.497), 82 (1.480), ...
    Geweke max|z|: median 5.51, max 17.84;  48 of 50 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 50 of 52 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.

```

Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so R̂ is often above
1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error on
held-out data. The plot of the draws of σ² shows their slow descent in the first chain:

```js
await bm.plots.plotConvergenceDiagnostics(bartMachineFr).save("images/convergence_diagnostics_chains.png", { width: 1200, height: 840 });
```

![Convergence diagnostics of four dispersed chains](images/convergence_diagnostics_chains.png)

Successive draws of a chain are strongly autocorrelated. With `thin: 20`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:

```js
const bartMachineThin = await bm.bartMachine(XFr, yFr, { numChains: 4, dispersedStarts: true, thin: 20, seed: 1 });
c = bartMachineThin.convergence();
check(1431, { sigsq: [c.rhat, c.essBulk, c.essTail] });
console.log({ rhat: round(c.rhat, 2), essBulk: round(c.essBulk, 2), essTail: round(c.essTail, 2) });
```

```
{ rhat: 1.17, essBulk: 16.2, essTail: 68.51 }
```

The first two rows of its `bartMachineConvergenceDiagnostics()`, as R's vignette shows them:

```js
const diagnosticsThin = (await bartMachineThin.bartMachineConvergenceDiagnostics(XFr)).results;
check(1431, { num_leaves: ["rhat", "ess_bulk", "ess_tail"].map((name) => diagnosticsThin[name][1]) });
console.log(["sigsq", "num_leaves"].map((row, i) => ({ row, rhat: round(diagnosticsThin.rhat[i], 2), essBulk: round(diagnosticsThin.ess_bulk[i], 2),
  essTail: round(diagnosticsThin.ess_tail[i], 2) })));
```

```
[
  { row: 'sigsq', rhat: 1.17, essBulk: 16.2, essTail: 68.51 },
  { row: 'num_leaves', rhat: 1.05, essBulk: 63.85, essTail: 596.95 }
]
```

The rows are σ² and the number of leaves. The R̂ of the number of leaves fell from 1.29 to 1.05 and that of σ² stayed at about 1.17 (1.18 without
thinning), and the effective sample sizes rose (from 16 and 11), with the same 1,000 draws. The chains still do not agree fully, so thinning does not
replace a longer burn-in. With `numWarmStart: 5`, the first 5 burn-in iterations instead draw every tree from the root down, scoring the split values
of all predictors (He and Hahn 2023), which can be a much faster way to a good start.

## Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of f(x), and their quantiles are *credible
intervals* for the conditional expectation of y. *Prediction intervals* for a new response add the noise: given a posterior sample, a new response is
normal around its prediction with that sample's σ², so the posterior predictive distribution is a mixture of as many normal distributions as there are
samples, and the interval has its quantiles as ends. For the 100th automobile:

```js
const row100 = rows(X, [99]);
const ci100 = await bartMachineCv.calcCredibleIntervals(row100, { confLevel: 0.95 });
const pi100 = await bartMachineCv.calcPredictionIntervals(row100, { confLevel: 0.95 });
check(1664, { ci: ci100.row(0) });
check(1672, { pi: pi100.row(0) });
console.log(round(ci100.row(0), 2), round(pi100.row(0), 2));
```

```
[ 8.75, 8.99 ] [ 8.66, 9.07 ]
```

Both return a `Matrix` with a row per observation and its lower and upper ends. The prediction interval is wider, as it has the noise too.
`bartMachineGetPosterior` returns the draws themselves, a row per row of the data and a column per draw, from which any posterior summary can be
computed.

How often do the intervals contain their target? When f is known this can be checked: a credible interval should be compared with the true f(x), a
prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and 10,000 new
observations (drawn by R with `set.seed(13)`):

```js
const test = readCsv(`${DATA}/friedman_intervals_test.csv`);
const yTest = test.y, fTest = test.f, XTest = without(test, "y", "f");
const covered = (ends, v) => mean(v.map((x, i) => Number(ends.get(i, 0) <= x && x <= ends.get(i, 1))));
const coverageCi = covered(await bartMachineFr.calcCredibleIntervals(XTest), fTest);
const coveragePi = covered(await bartMachineFr.calcPredictionIntervals(XTest), yTest);
check(1710, { coverage: coverageCi });
check(1717, { coverage: coveragePi });
console.log(coverageCi, coveragePi);
const first500 = rows(XTest, range(0, 500));
await (await bm.plots.plotYVsYhat(bartMachineFr, first500, fTest.slice(0, 500), { intervals: "credible", inSample: false })).save("images/y_vs_yhat_credible.png");
await (await bm.plots.plotYVsYhat(bartMachineFr, first500, yTest.slice(0, 500), { intervals: "prediction", inSample: false })).save("images/y_vs_yhat_prediction.png");
```

```
0.9733 0.9705
```

![Credible intervals against the true f(x)](images/y_vs_yhat_credible.png) ![Prediction intervals against the
response](images/y_vs_yhat_prediction.png)

The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new response for
97.05%. The plots show the first 500 of them, against the true f(x) and against y; a blue dot is a value inside its interval, a red cross one outside.

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 89% of the time for n = 250 and 85% for n = 1,000; with
four chains and the same number of draws, 97% for both. In R a model has one chain per core unless `num_chains` is set; in this package one per
thread. Set `numChains: 4` or more whenever intervals matter; the chains do not need several threads, although they run faster on them.

## Checking the predictions

The checks of *Assumption checking* ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be
trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model
is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third
judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings
(and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. A model does not keep its
training data, so the checks take them again. A result has R's tables, R's text, which is what it prints, and R's plot.

### Calibration

If the predictive distribution is right, a central interval of *every* level contains the share of the responses that it states, not only the one of
95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0
and 1 (Gneiting, Balabdaoui and Raftery 2007). `checkCalibration` computes the PIT of every row and tests its uniformity. For the cross-validated
model of the automobile data:

```js
const calibrationCv = await bartMachineCv.checkCalibration(X, { seed: 1, plot: false });
check(1813, { table: tableRows(calibrationCv) });
console.log(calibrationCv.text().trimEnd());
```

```
      test  statistic df   p_value   n
1 location  0.6240070 NA 0.5326230 160
2   spread -0.7411229 NA 0.4586189 160
3 skewness -1.0195363 NA 0.3079484 160
4  omnibus  1.9781021  3 0.5769641 160
```

The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. `location` is positive if the
responses are higher than predicted, `spread` is positive if the intervals are too narrow and negative if they are too wide, and `omnibus` is the sum
of the three squares. None of them finds anything here: the 50%, 80% and 95% intervals of the held-out rows contain 52.5%, 81.2% and 91.9% of the
prices.

The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise, quantiles or nonparametric
errors, where a test of normal residuals does not apply, and for counts. We use counts to show a model that fails. `bm.bartMachineCount` fits Poisson
and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts drawn by R with `set.seed(1)` (in
`data/counts.csv`), vary more than a Poisson distribution allows:

```js
const countData = readCsv(`${DATA}/counts.csv`);
const XCount = without(countData, "y"), yCount = countData.y;
const poisson = await bm.bartMachineCount(XCount, yCount, { seed: 1, numThreads: 4 });
const negativeBinomial = await bm.bartMachineCount(XCount, yCount, { family: "negative_binomial", seed: 1, numThreads: 4 });
const calibrationPoisson = await poisson.checkCalibration(XCount, { seed: 1 });
const calibrationNegativeBinomial = await negativeBinomial.checkCalibration(XCount, { seed: 1 });
check(1834, { table: tableRows(calibrationPoisson) });
console.log(calibrationPoisson.text().trimEnd());
await calibrationPoisson.figure.save("images/calibration_poisson.png", { width: 800, height: 600 });
await calibrationNegativeBinomial.figure.save("images/calibration_negative_binomial.png", { width: 800, height: 600 });
```

```
      test  statistic df      p_value   n
1 location  -4.568419 NA 4.914175e-06 400
2   spread  18.590045 NA 3.868561e-77 400
3 skewness  -2.962469 NA 3.051826e-03 400
4  omnibus 375.236431  3 5.113164e-81 400
```

The large positive `spread` says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has p = 0.90, and the 95% intervals contain 94%.

![Calibration of the Poisson model](images/calibration_poisson.png) ![Calibration of the negative binomial
model](images/calibration_negative_binomial.png)

In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The Poisson model's intervals are too narrow at every level.

Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one σ² are when the noise changes with a predictor; the tests of *Constant variance* look for that. In a small simulation in R (60 data
sets of 300 rows per model; `calibration/model_diagnostics/` in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5%
level and found overdispersed counts always.

### Simulated against observed responses

A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, `checkPosteriorPredictive` gives:

```js
const predictive = await poisson.checkPosteriorPredictive(XCount, { seed: 1, plot: false });
check(1892, { table: predictive.table.flatMap((t) => [t.observed, t.mean, t.lower, t.upper, t.p_value, t.num_draws]) });
console.log(predictive.text().trimEnd());
```

```
    statistic  observed      mean     lower     upper p_value num_draws
1 share_zeros  0.192500  0.048510  0.027500  0.070000   0.000      1000
2    variance 33.962249 17.657941 13.679826 22.223800   0.000      1000
3    skewness  2.358803  2.513833  1.697597  3.802644   0.878      1000
4         max 42.000000 34.873000 24.000000 50.000000   0.332      1000
```

The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
(smallest p-value 0.79). `statistics` takes other choices, also a function of yours. By default the simulated responses are in sample, since
out-of-fold ones, which need `kFolds` fits, found the same faults about equally often in the simulation.

To choose between models that differ in their noise, `logPredictiveDensity` adds up the logarithms of the densities that the models of the other folds
give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:

```js
const densities = [await poisson.logPredictiveDensity(XCount, { seed: 1 }), await negativeBinomial.logPredictiveDensity(XCount, { seed: 1 })];
check(1912, { table: densities.flatMap(({ table: [t] }) => [t.log_density, t.se, t.mean, t.n]) });
for (const density of densities) console.log(density.text().trimEnd());
```

```
  log_density       se     mean   n
1   -1447.268 60.90164 -3.61817 400
  log_density      se      mean   n
1   -1058.751 21.0303 -2.646878 400
```

The same seed gives both models the same folds, so the two can be compared row by row: `pointwise` of a result has the log density of every one. The
negative binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling
(Vehtari, Gelman and Gabry 2017), whose weights can be unstable for models as flexible as BART.

### Where the model is wrong

A model can be calibrated on the whole and still predict too low in one part of the data. `checkSystematicErrorRegions` fits a small tree to the
held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
same tree is fitted to the errors with random signs. For the automobile data no region stands out (all p ≥ 0.865). In the next example, the model is
given only one of three predictors. The response, in `data/error_regions.csv` (500 rows drawn by R with `set.seed(1)`), is 2 x₁ plus 3 where x₂ > 0.8
and x₃ > 0.7, plus standard normal noise:

<!-- helper -->
```js
// columns of a table as R prints them: each number with the decimals that 7 significant digits of all the numbers of its column need
function showColumns(records, names) {
  const cells = names.map((name) => {
    const values = records.map((record) => record[name]);
    if (typeof values[0] === "string") return [name, ...values];
    const digits = values.map((v) => (v === 0 ? "0" : v.toFixed(Math.max(0, 6 - Math.floor(Math.log10(Math.abs(v)))))));
    const decimals = Math.max(...digits.map((text) => (text.split(".")[1] ?? "").replace(/0+$/, "").length));
    return [name, ...values.map((v) => v.toFixed(decimals))];
  });
  const widths = cells.map((column) => Math.max(...column.map((cell) => cell.length)));
  for (const i of range(0, records.length + 1)) console.log(cells.map((column, j) => column[i].padStart(widths[j])).join(" "));
}
```

```js
const regionData = readCsv(`${DATA}/error_regions.csv`);
const XRegion = { x1: regionData.x1 };
const withoutX2X3 = await bm.bartMachine(XRegion, regionData.y, { seed: 1, numThreads: 4 });
const regions = await withoutX2X3.checkSystematicErrorRegions(XRegion, { searchIn: without(regionData, "y"), seed: 1, plot: false });
check(1934, { table: regions.table.flatMap((t) => [t.n, t.mean_error, t.p_value]) });
showColumns(regions.table, ["region", "n", "mean_error", "p_value"]);
```

```
                     region   n mean_error p_value
  x2 > 0.7776 & x3 > 0.6982  29  2.7422578   0.005
x2 <= 0.7776 & x3 <= 0.8824 345 -0.2106883   0.145
 x2 <= 0.7776 & x3 > 0.8824  43  0.2661251   0.970
 x2 > 0.7776 & x3 <= 0.6982  83 -0.1460732   1.000
```

The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. `checkCalibration` finds nothing wrong with
this model (omnibus p = 0.33): its σ² takes in what the mean leaves out. `searchIn` is what finds the region, as the errors do not depend on the
model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors that are symmetric about 0.
For others it is approximate: with a right model, the smallest p-value was below 0.05 in 13% of the simulated data sets for a binary response and in
10% for negative binomial counts, so for these take the regions as a hint.

### New rows far from the training data

Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
is an extrapolation. `checkExtrapolation` computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:

```js
const newCars = { ...rows(X, range(0, 3)), horsepower: [100, 200, 600], width: [66, 66, 90] };
const extrapolation = await bartMachineCv.checkExtrapolation(X, newCars, { plot: false });
check(1965, { table: extrapolation.table.flatMap((t) => [t.dissimilarity, t.nearest + 1]) });   // R counts rows from 1
console.log(extrapolation.text().trimEnd());
```

```
  dissimilarity flagged nearest           outside
1    0.02560638   FALSE       1                  
2    0.67449839   FALSE       2                  
3    3.98780650    TRUE      77 width, horsepower
```

The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
narrow its interval. The text counts the training rows from 1, as R does; the table of the result counts them from 0.

# Understanding a model

This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
depend on them.

## Variable importance

Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's `investigate_var_importance` averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). `bm.investigateVarImportance` builds those models, and its `figure()` draws the
averages with 95% confidence intervals:

```js
const modelOptions = { k: 2, nu: 3, q: 0.99, numChains: 4, seed: 1 };   // those of bartMachineCv, besides its number of trees
const importance = await bm.investigateVarImportance(X, y, { numReplicates: 20, ...modelOptions });
await importance.figure().save("images/var_importance.png", { width: 1200, height: 600 });
```

![Inclusion proportions](images/var_importance.png)

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule, a predictor that a tree splits on many times (to fit a nonlinear effect, say) counts
once (`type: "trees"`, R's `type = "trees"`):

```js
const vi = await bm.investigateVarImportance(X, y, { type: "trees", numReplicates: 5, ...modelOptions });
const top5 = Object.entries(vi.mean).sort((a, b) => b[1] - a[1]).slice(0, 5);
check(2027, { props: top5.map(([, v]) => v), names: top5.map(([name]) => name) });
console.log(Object.fromEntries(top5.map(([name, v]) => [name, round(v, 3)])));
```

```
{
  horsepower: 0.089,
  curb_weight: 0.089,
  width: 0.074,
  city_mpg: 0.067,
  length: 0.061
}
```

`getVarCountsOverChain()` gives the number of splits on each feature in each posterior draw, and `getVarPropsOverChain()` their shares.

## Tests

R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
a set of variables or any variable matters (`cov_importance_test`), and whether a linear model would have captured the relationship
(`linearity_test`). (The checks of BART's own assumptions are in *Assumption checking*.)

### Does a variable matter?

Does xⱼ affect the response, controlling for the other variables? We record the pseudo-R² of the model, then permute the column of xⱼ, which destroys
any relationship between xⱼ and y, build a model of the permuted data and record its "null" pseudo-R², and repeat. The p value is the share of the
models, the null ones and the model itself, whose pseudo-R² is at least as large: if b of B null samples are, p = (b + 1) / (B + 1), which is never
zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a set of covariates, the rows of their
columns are permuted together, which keeps the relations between them; to test all covariates, the response is permuted instead. The models of the
null samples have the settings of the model, including its number of chains.

```js
const top10 = ["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"];
const cvOptions = { ...modelOptions, numTrees: 200 };
const tests = {
  width: await bm.covImportanceTest(X, y, { covariates: "width", ...cvOptions }),
  body_style: await bm.covImportanceTest(X, y, { covariates: "body_style", ...cvOptions }),
  "the 10 most split-on": await bm.covImportanceTest(X, y, { covariates: top10, ...cvOptions }),
  "all covariates": await bm.covImportanceTest(X, y, cvOptions),
};
check(2137, { pvals: Object.values(tests).map((t) => t.pValue) });
console.log(Object.fromEntries(Object.entries(tests).map(([name, t]) => [name, round(t.pValue, 3)])));
for (const [i, [name, t]] of Object.entries(tests).entries()) await t.figure({ title: name }).save(`images/permutation_test_${i + 1}.png`, { width: 600, height: 450 });
```

```
{
  width: 0.98,
  body_style: 0.525,
  'the 10 most split-on': 0.03,
  'all covariates': 0.01
}
```

![width](images/permutation_test_1.png) ![body_style](images/permutation_test_2.png) ![the 10 most split-on](images/permutation_test_3.png) ![all
covariates](images/permutation_test_4.png)

`body_style` is a factor: its indicators are permuted together. Neither `width` (p = 0.98) nor `body_style` (p = 0.52) has a significant effect at the
5% level, and the ten most split-on variables together have an effect (p = 0.03), but not a strong one, although they clearly matter. Permuting
`width` leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. The other reason is the test statistic, the *in-sample* pseudo-R²: a
model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other predictors, can even
give the trees more ways to fit the training data. A large p value is therefore no proof that a variable is useless. The test of all covariates is
extremely significant (p < 0.01), as it should be. The plots show the null samples and, as a blue line, the model.

R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more (the sequential p value of Besag and Clifford
1991); without an effect this saves most of the time. So can `bm.covImportanceTest` with `stopAlpha`. The tests above build all the null models, as
R's vignette does.

### Is a linear model enough?

The package can also check an assumption of the *linear* model: that the response is a linear function of the predictors. R's `linearity_test`,
`bm.linearityTest` here, fits a linear model, builds a model of its residuals and compares its fit with that of models of null draws of the residuals,
as the test of all covariates (see *Does a variable matter?*) does. The null draws are not permutations but sign flips: each residual keeps its record
and its size, divided by √(1 - hᵢ) with hᵢ its leverage, and gets a random sign, and the regression on the design is taken once more. If the noise is
independent and symmetric about 0, a random sign does not change its distribution, whatever its variance, so the test keeps its level when the noise
has unequal variances, which permuting the residuals does not (the wild bootstrap, Wu 1986, Mammen 1993; a sign-flip test, Hemerik, Goeman and Finos
2020). The scaling gives each record the variance of its noise again (Davidson and Flachaire 2008), and the second regression makes the draws
orthogonal to the design, as the residuals are (Freedman and Lane 1983); without it the null models fitted the linear trend that the draws had, and
the test was conservative.

```js
const linearity = await bm.linearityTest(X, y, { numPermutations: 100, seed: 1, numChains: 4 });
check(2213, { pval: linearity.pValue });
console.log(linearity.pValue);
```

```
0.009900990099009901
```

None of the 100 models of null draws predicted them as well as the model of the actual residuals (p = 1/101, the smallest p value possible with 100
draws): a linear model misses part of the relationship.

## Partial dependence

How does xⱼ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

$$f_j(x_j) = \mathbb{E}_{\mathbf{x}_{-j}}\left[f(x_j, \mathbf{x}_{-j})\right]$$

is estimated by f̂ⱼ(xⱼ) = 1/n ∑ᵢ₌₁ⁿ f̂(xⱼ, x<sub>-j,i</sub>), the average prediction over the training data with xⱼ set to a value. As BART has a
posterior distribution, each draw gives such an average, and their quantiles are credible bands. R's `pd_plot` evaluates it at the 5th, 10th, 20th,
..., 90th and 95th percentiles of the predictor (`bm.plots.PD_QUANTILES`), which `quantile` computes as R's `quantile` does:

```js
for (const feature of ["horsepower", "stroke"]) {
  const values = [...new Set(bm.plots.PD_QUANTILES.map((p) => quantile(X[feature], p)))];
  await (await bartMachineCv.pdPlot(X, feature, values)).figure.save(`images/pd_${feature}.png`, { width: 600, height: 450 });
}
const horsepower = [0.05, 0.95].map((p) => quantile(X.horsepower, p));
const pd = (await bartMachineCv.pdPlot(X, "horsepower", horsepower, { plot: false })).averages;
const prices = Array.from(engineReduce(pd, { ofRows: true, mean: true }), Math.exp); // the means over the draws, as R's (by the engine)
check(2270, { prices });
console.log(round(prices, -1));
```

```
[ 9390, 11580 ]
```

![horsepower](images/pd_horsepower.png) ![stroke](images/pd_stroke.png)

Over most of the range of `horsepower`, the price is predicted to increase by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. `stroke` seemed relatively unimportant, and its partial dependence is small,
yet nonlinear.

`partialDependence` returns the average for every posterior draw (a row per value and a column per draw), for plots of your own; R's `prop_data`, a
random share of the rows, is a subset of the rows here.

## Drawing the trees

The sections above summarize a model over all its trees. The trees themselves can be drawn: with `printTreeIllustrations`, a fit draws, after the
model is built, the trees of every posterior sample side by side into a PNG file in the working directory: `BART_sample_00001.png`,
`BART_sample_00002.png`, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
and four posterior samples:

```js
await bm.bartMachine(X, y, { numTrees: 3, numSamples: 4, numChains: 1, seed: 10, printTreeIllustrations: true });
const pictures = readdirSync(".").filter((name) => name.startsWith("BART_sample_")).sort();
console.log(pictures.join(" "));
renameSync(pictures[0], "images/tree_illustrations.png");
for (const name of pictures.slice(1)) unlinkSync(name);
```

```
BART_sample_00001.png BART_sample_00002.png BART_sample_00003.png BART_sample_00004.png
```

![The trees of the first posterior sample](images/tree_illustrations.png)

A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches
a leaf (blue). A nominal predictor is split through the indicators of its levels, so `wheel_drive_fwd <= 0` sends the cars without front-wheel drive
to the left. For regression, the value of a leaf is on the scale of the response (here the logarithm of the price), as if its tree were the whole
model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice (m - 1 times)
the middle of the range of y, around which every tree is centered. For classification the values are those of the trees on the probit scale. For a
model that handles missing values, the picture does not show the side to which a split sends them; `extractRawNodeData` returns it, with everything
else about the nodes.

The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts,
censoring, heteroskedastic noise), whose picture has the trees of f only, and for the model that the cross-validated fit finally builds. Models of
more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles) refuse it. So does the package in a browser,
which has no files to write to.

# Missing data and variable selection

This section fits models to data with missing values and selects the predictors that matter (the methods are in *Missing data in bartMachine* and
*Variable selection by permutation* above).

## Incorporating missing data

bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): a splitting rule
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. With `missingIndicators`, indicators of
the missing values are added to the predictors. A model of all 201 automobiles:

```js
const automobileAll = readCsv(`${DATA}/automobile.csv`);
y = automobileAll.log_price;
X = without(automobileAll, "log_price");
bartMachine = await bm.bartMachine(X, y, { useMissingData: true, missingIndicators: true, seed: 1, numThreads: 4 });
summary(bartMachine, 2393);
```

```
bartMachine v2.4.0 for regression

Missing data feature ON
training data size: n = 201 and p = 50 
built in 0 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 0.016 
avg sigsq estimate after burn-in: 0.00879 
split R-hat for f(x), largest of 50 training rows: 1.524 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
sampling error of the mean prediction: 0.00071 of the variance of y (4 chains) 

in-sample statistics:
 L1 = 10.9 
 L2 = 0.95 
 rmse = 0.07 
 Pseudo-Rsq = 0.9811
p-val for shapiro-wilk test of normality of residuals: 0.22953 
p-val for zero-mean noise: 0.94426 

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


```

The model has the 41 rows with missing values, and p rose from 41 to 50. (For the least-squares estimate of σ² in the summary, a missing value is
replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

```js
const completeFeatures = (await bm.bartMachine(without(complete(automobileAll), "log_price"), complete(automobileAll).log_price,
  { numSamples: 10, numBurnIn: 10, seed: 1 })).features;
const newFeatures = bartMachine.features.filter((f) => !completeFeatures.includes(f));
check(2427, { names: newFeatures });
console.log(newFeatures);
```

```
[
  'engine_location_rear',
  'engine_type_rotor',
  'fuel_system_4bbl',
  'fuel_system_spfi',
  'M_normalized_losses',
  'M_bore',
  'M_stroke',
  'M_horsepower',
  'M_peak_rpm'
]
```

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

```js
bartMachine = await bm.bartMachine(X, y, { useMissingData: true, seed: 1, numChains: 4 });
const xStar = rows(X, [19]);
let ciStar = await bartMachine.calcCredibleIntervals(xStar);
check(2460, { ci: ciStar.row(0) });
console.log(round(ciStar.row(0), 2));
xStar.curb_weight = [null];
xStar.symboling = [null];
ciStar = await bartMachine.calcCredibleIntervals(xStar);
check(2468, { ci: ciStar.row(0) });
console.log(round(ciStar.row(0), 2));
```

```
[ 8.62, 8.9 ]
[ 8.61, 9.31 ]
```

To impute missing values instead, do so before fitting.

## Selecting variables

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the 1 - α quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the null
proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. The models on permuted responses have one chain, as in R:

```js
const vs = await bm.varSelectionByPermute(X, y, { model: { useMissingData: true, seed: 1, numChains: 1 } });
const byShare = (names) => [...names].sort((a, b) => vs.inclusionProportions[b] - vs.inclusionProportions[a]);
check(2498, { names: byShare(vs.local) });
check(2508, { names: byShare(vs.globalMax) });
check(2514, { names: byShare(vs.globalSe) });
console.log(byShare(vs.local));
console.log(byShare(vs.globalMax));
console.log(byShare(vs.globalSe));
await vs.figure({ numVarPlot: 30 }).save("images/variable_selection.png", { width: 1200, height: 900 });
```

```
[
  'horsepower',
  'curb_weight',
  'city_mpg',
  'wheel_base',
  'width',
  'body_style_convertible',
  'engine_type_ohc',
  'engine_type_l'
]
[ 'horsepower', 'curb_weight' ]
[ 'horsepower', 'body_style_convertible' ]
```

The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules:

![Variable selection](images/variable_selection.png)

In the top panel, a predictor is selected by the local rule (a solid dot) if its inclusion proportion exceeds the green line, a threshold from its own
permutation distribution, and not (an open dot) otherwise. In the bottom panel, the red line is the cutoff of the global max rule and the blue lines
those of the global SE rule: a solid dot passes the first, an asterisk only the second, and an open dot neither.

How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
(`calibration/inference/var_selection_study.R`, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to α in every setting. This is a property of the rules, not of their implementation
(the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection, which costs power
for weak effects, so the local rule is the one to use when weak effects matter.

Which rule is best depends on how sparse the problem is, which is usually unknown. R's `var_selection_by_permute_cv` chooses the rule by
cross-validation, and here it chooses the local rule. The package has it as `bm.varSelectionByPermuteCv`, with R's results; it repeats the selection
in every fold, so this page does not run it.

# Priors and interactions

This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.

## Informed prior information on covariates

Prior information about the predictors can be given as weights, which the engine normalizes into probabilities: covariates believed to matter are then
proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,

$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{7}$$

with 5 predictors that matter and 95 that do not, and σ = 1: 500 observations for training and 500 for testing (drawn by R with `set.seed(11)`). We
give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

```js
const p = 5, p0 = 95;
const prior = [...Array(p).fill(10), ...Array(p0).fill(1)];
let train = readCsv(`${DATA}/friedman_informed_train.csv`);
let testData = readCsv(`${DATA}/friedman_informed_test.csv`);
y = train.y; X = without(train, "y");
let yTest2 = testData.y, XTest2 = without(testData, "y");

bartMachine = await bm.bartMachine(X, y, { sparse: false, seed: 1, numChains: 4 });
const bartMachineInformed = await bm.bartMachine(X, y, { covPriorVec: prior, sparse: false, seed: 1, numChains: 4 });
const rmseDefault = rmse(await bartMachine.predict(XTest2), yTest2), rmseInformed = rmse(await bartMachineInformed.predict(XTest2), yTest2);
check(2654, { rmse: rmseDefault });
check(2663, { rmse: rmseInformed });
console.log(rmseDefault, rmseInformed);
```

```
1.5705891833580345 1.247462207901768
```

Both models turn off the sparse prior, which is on by default since bartMachine 2.3.0, so that the weights are the only prior information. A correctly
informed prior improves the predictions substantially. Which predictors matter is often unknown; with `sparse` the weights are parameters with the
sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given as above are then their
prior means:

```js
const bartMachineSparse = await bm.bartMachine(X, y, { sparse: true, seed: 1, numChains: 4 });
const rmseSparse = rmse(await bartMachineSparse.predict(XTest2), yTest2);
check(2681, { rmse: rmseSparse });
console.log(rmseSparse);
```

```
1.2303993519948762
```

The inclusion proportions of the sparse model show which predictors it uses:

```js
console.log(Object.fromEntries(Object.entries(bartMachineSparse.getVarPropsOverChain()).sort((a, b) => b[1] - a[1]).slice(0, 7).map(([name, v]) => [name, round(v, 3)])));
```

```
{
  X1: 0.295,
  X2: 0.26,
  X4: 0.161,
  X3: 0.146,
  X5: 0.09,
  X14: 0.008,
  X7: 0.007
}
```

In R the posterior means of the weights (`bart_machine_sparse$fit$split_probs`) single out the five predictors that matter: 0.284, 0.253, 0.158, 0.142
and 0.089 for x₁, x₂, x₄, x₃ and x₅, and at most 0.007 for the others; the package does not return them. By default the weights of the indicators of a
factor's levels are divided by the number of levels, so that a factor has the weight of a numeric column. With `factorOrders: 30`, every factor with
more than two levels is represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random
sets of levels, as in flexBART (Deshpande 2025).

## Interaction effect detection

Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on xⱼ we count the rules on xₖ
below it, adding the counts of (j, k) and (k, j). Summed over the trees and the posterior draws, and averaged over 25 models, they show which
interactions the model uses (`bm.interactionInvestigator`, R's `interaction_investigator`). On the Friedman function with 10 covariates (500
observations, drawn by R with `set.seed(12)`):

```js
train = readCsv(`${DATA}/friedman_interactions_train.csv`);
y = train.y; X = without(train, "y");
bartMachine = await bm.bartMachine(X, y, { seed: 1, numChains: 4 });
const interactions = await bm.interactionInvestigator(X, y, { numReplicates: 25, seed: 1, numChains: 4 });
await interactions.figure({ numVarPlot: 10 }).save("images/interactions.png", { width: 1200, height: 600 });
```

![Interactions](images/interactions.png)

The interaction between x₁ and x₂ is by far the most important one: the model finds the single true interaction, sin(π x₁ x₂). `interactions.mean` and
`interactions.sd` have the numbers of the figure. Which of these interactions are *significant* is not addressed here.

## Interaction constraints

`interactionConstraints` restricts which predictors may interact: a list of groups of columns (names, or numbers from 0 in JavaScript). Below splits
on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A
group of one predictor makes its effect additive. In the Friedman function only x₁ and x₂ interact, so we allow that interaction alone, and compare
with the default model on 1,000 test observations:

```js
testData = readCsv(`${DATA}/friedman_interactions_test.csv`);
yTest2 = testData.y; XTest2 = without(testData, "y");
const bartMachineConstrained = await bm.bartMachine(X, y, { interactionConstraints: [["X1", "X2"], ["X3"], ["X4"], ["X5"]], seed: 1, numChains: 4 });
const rmseFree = rmse(await bartMachine.predict(XTest2), yTest2), rmseConstrained = rmse(await bartMachineConstrained.predict(XTest2), yTest2);
check(2803, { rmse: rmseFree });
check(2814, { rmse: rmseConstrained });
console.log(rmseFree, rmseConstrained);
```

```
1.2183876365019883 1.1817426414450958
```

The noise predictors x₆, …, x₁₀ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed prior does.

## Split values from a grid

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With `numCuts` it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

```js
const heavy = readCsv(`${DATA}/heavy_tailed_train.csv`), heavyTest = readCsv(`${DATA}/heavy_tailed_test.csv`);
const bartMachineDefault = await bm.bartMachine(without(heavy, "y"), heavy.y, { seed: 2, numChains: 4 });
const bartMachineGrid = await bm.bartMachine(without(heavy, "y"), heavy.y, { numCuts: 100, seed: 2, numChains: 4 });
const rmseNoGrid = rmse(await bartMachineDefault.predict(without(heavyTest, "y")), heavyTest.y);
const rmseGrid = rmse(await bartMachineGrid.predict(without(heavyTest, "y")), heavyTest.y);
check(2840, { rmse: rmseNoGrid });
check(2856, { rmse: rmseGrid });
console.log(rmseNoGrid, rmseGrid);
```

```
42.26120573106561 36.351886057144505
```

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
3% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

# Extensions of the model

Version 2.3.0 of R's package extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses and
noise whose variance depends on the predictors (the subsections "A Linear Part and Random Intercepts", "Censored Responses" and "Heteroskedastic BART"
of R's vignette). The package has them too: `bm.bartMachineExtended` gives models with these additions, with R's numbers. Their examples are in R's
vignette; here several models are averaged, as in R's last subsection.

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. `bm.bartMachineArr` builds the 10 models from the data and the options,
the first being the model of `bm.bartMachine`, and `bm.predictBartMachineArr` averages the predictions as R does. On the Friedman data with 10
covariates and the 1,000 test observations of "Interaction constraints":

```js
const arrTrain = readCsv(`${DATA}/friedman_interactions_train.csv`), arrTest = readCsv(`${DATA}/friedman_interactions_test.csv`);
const bartMachineArr = await bm.bartMachineArr(without(arrTrain, "y"), arrTrain.y, 10, { seed: 1, numChains: 4 }); // R's bartMachineArr(bart_machine, R = 10)
const yHatArr = await bm.predictBartMachineArr(bartMachineArr, without(arrTest, "y"));
const rmseArr = Math.sqrt(mean(Array.from(yHatArr, (v, i) => (v - arrTest.y[i]) ** 2)));
check(3208, { rmse: rmseArr });
console.log(rmseArr);
```

```
1.1877949535404637
```

The RMSE is lower than the 1.218 of the single model, at ten times the cost.

# Saving and reproducing

This section saves a model and reads it back, also in another language, and gets the same results again.

## Model persistence across sessions and languages

A model is written to a file (`bartMachineSave`), or turned into bytes (`toBytes()`, read by `fromBytes()`, e.g. in a browser), in the engine's own
format, which the packages for every language read alike: R reads it with `bart_machine_load()`, and a model built here predicts the same in R, Python
or Julia. The training data are not in the file, nor the names of the two classes of a classification model (give them to `bartMachineLoad`).

```js
bartMachine = await bm.bartMachine(X, y, { seed: 1, numChains: 4 }); // R's bartMachine(X, y, seed = 1), on the Friedman data above
const path = join(mkdtempSync(join(tmpdir(), "bart-")), "bart_demo.bart");
await bartMachine.bartMachineSave(path); // R's bart_machine_save(bart_machine, "bart_demo.bart")
const loaded = await bm.bartMachineLoad(path); // R's bart_machine_load("bart_demo.bart"), in this or any other language
const first4 = await loaded.predict(rows(X, range(0, 4)));
const size = statSync(path).size / 1e6;
const original4 = await bartMachine.predict(rows(X, range(0, 4)));
const sameBits = first4.every((v, i) => v === original4[i]);
check(3246, { y_hat: first4 });
check(3323, { size, same: Number(sameBits) });
console.log(round(first4, 6), size, sameBits);
```

```
[ 11.793451, 22.800002, 17.371068, 4.943553 ] 1.29143 true
```

The training data are the Friedman data above (n = 500, p = 10); the file is that of R, byte for byte, and its size is R's. The file has the trees,
the σ² draws and how new data are made into the model's features. A loaded model predicts and gives intervals, but functions that need the training
data, and the plots of the sampler's record, need the model to be fitted again.

## Reproducibility

The `seed` makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
from the seed, so that with `numChains` a seeded model is the same for any number of threads, and on every platform:

```js
const bm4 = await bm.bartMachine(X, y, { numChains: 4, seed: 1, numThreads: 4 });
const bm1 = await bm.bartMachine(X, y, { numChains: 4, seed: 1, numThreads: 1 });
const p4 = await bm4.predict(X), p1 = await bm1.predict(X);
const same = p4.every((v, i) => v === p1[i]);
check(3407, { same });
console.log(same);
```

```
true
```

The seed also decides every random step of the functions that use it: the folds of `kFoldCv`, the permutations of `covImportanceTest` and
`varSelectionByPermute`, and the models of `investigateVarImportance` and `interactionInvestigator`. Calling one of them twice gives the same result;
to see how much a result varies, use another seed. Without a seed, models differ from run to run.

# Features for classification

The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are `Pima.te` of the R package MASS, which is under the GPL, so they are not in the
repository: they are downloaded from the Rdatasets collection the first time, and checked to be the data of R's vignette:

<!-- helper -->
```js
const PIMA_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv";
const PIMA_SHA256 = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032";
const pimaFile = `${DATA}/downloaded/Pima.te.csv`;
if (!existsSync(pimaFile)) {
  mkdirSync(`${DATA}/downloaded`, { recursive: true });
  const response = await fetch(PIMA_URL);
  if (!response.ok) throw new Error(`${PIMA_URL}: ${response.status}`);
  writeFileSync(pimaFile, Buffer.from(await response.arrayBuffer()));
}
const digest = createHash("sha256").update(readFileSync(pimaFile)).digest("hex");
if (digest !== PIMA_SHA256) throw new Error(`${PIMA_URL} has changed: SHA-256 ${digest}, expected ${PIMA_SHA256}`);
const pima = without(readCsv(pimaFile), "rownames");
X = without(pima, "type");
y = pima.type;
console.log({ No: y.filter((v) => v === "No").length, Yes: y.filter((v) => v === "Yes").length });
```

```
{ No: 223, Yes: 109 }
```

A model for classification has the same settings except q and ν, as there is no σ². A response of two classes makes a classification model; it
predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor. (In JavaScript the target is the
second class in sorted order unless `positiveClass` says otherwise, so we give `positiveClass: "No"`.) For classification, R's `bartMachineCV` chooses
the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted probability and the 0/1 outcome), over m ∈ {50,
200}. Since bartMachine 2.3.0 a model for classification draws k (`sampleK`); its draws are more autocorrelated, so such a model keeps 1,500 posterior
samples by default instead of 1,000, about as many effective draws as 1,000 with a fixed k. As k is sampled, R tries only k = 2, the start of every
chain; the models of the folds have four chains here:

<!-- helper -->
```js
async function cvModelClassification(X, y, { kCvs = [2], numTreesCvs = [50, 200], seed = 1, ...options } = {}) {
  const points = kCvs.flatMap((k) => numTreesCvs.map((numTrees) => ({ numTrees, k })));
  const cv = await bm.kFoldCv(X, y, points, { kFolds: 5, seed, numChains: 4, ...options });
  const target = y.map((v) => v === options.positiveClass);
  const brier = points.map((_, j) => bm.classificationErrors(target, cv.predictions.column(j)).brier_score);
  const best = brier.indexOf(Math.min(...brier));
  const cvStats = points.map((point, j) => ({ ...point, oosError: brier[j] })).sort((a, b) => a.oosError - b.oosError);
  return { model: await bm.bartMachine(X, y, { seed, numThreads: 4, ...points[best], ...options }), best: points[best], cvStats };
}
```

```js
const classification = await cvModelClassification(X, y, { positiveClass: "No" });
bartMachineCv = classification.model;
check(3459, { k: classification.best.k, num_trees: classification.best.numTrees });
console.log(classification.best);
```

```
{ numTrees: 200, k: 2 }
```

R's summary of a classification model gives the largest split R̂ of f(x) at 50 training rows and the confusion matrix of the training data, with the
error rates of the rows and of the columns. `confusionMatrix` makes the same table of other predictions (the out-of-fold ones below):

<!-- helper -->
```js
// R's confusion matrix, from the counts of the engine (actual x predicted, "No" first): the counts, the error of each actual class (model errors)
// and of each predicted class (use errors), computed as R does
function confusionMatrix(n, classes = ["No", "Yes"]) {
  const rowTotal = (i) => n[i][0] + n[i][1], colTotal = (j) => n[0][j] + n[1][j];
  const table = [
    [n[0][0], n[0][1], n[0][1] / rowTotal(0)],
    [n[1][0], n[1][1], n[1][0] / rowTotal(1)],
    [n[1][0] / colTotal(0), n[0][1] / colTotal(1), (n[0][1] + n[1][0]) / (rowTotal(0) + rowTotal(1))],
  ];
  const head = `${"".padEnd(12)}${classes.map((c) => `predicted ${c}`.padStart(15)).join("")}${"model errors".padStart(14)}`;
  const names = [...classes.map((c) => `actual ${c}`), "use errors"];
  return { table, text: [head, ...table.map((r, i) => names[i].padEnd(12) + r.map((v, j) => v.toFixed(3).padStart(j < 2 ? 15 : 14)).join(""))].join("\n") };
}
```

```js
summary(bartMachineCv, 3470); // R's print(bart_machine_cv): its confusion matrix in the training data
```

```
bartMachine v2.4.0 for classification

k sampled: posterior mean 2.17, 95% interval 1.47 to 3.02
training data size: n = 332 and p = 7 
built in 0.3 secs on 4 cores, 200 trees, 250 burn-in and 1500 post. samples 

split R-hat for f(x), largest of 50 training rows: 1.026 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
sampling error of the mean prediction: 0.00018 of the variance of y (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       209.000        14.000        0.063
actual Yes       38.000        71.000        0.349
use errors        0.154         0.165        0.157

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


```

The out-of-fold Brier score of each grid point, from the lowest:

```js
check(3499, { table: classification.cvStats.flatMap((s) => [s.k, s.numTrees, s.oosError]) });
console.log(classification.cvStats.map((s) => ({ k: s.k, numTrees: s.numTrees, oosError: round(s.oosError, 4) })));
```

```
[
  { k: 2, numTrees: 200, oosError: 0.1577 },
  { k: 2, numTrees: 50, oosError: 0.158 }
]
```

With k drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.

A response of the numbers 0 and 1 is a regression unless `classification: true` is given; strings and booleans are classes.

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the
threshold does not change the model, only its labels. The threshold (R's `prob_rule_class`) is the option `probRuleClass` of `predictClass`:

```js
const bartMachine07 = await bm.bartMachine(X, y, { positiveClass: "No", seed: 1, numThreads: 4 });
summary(bartMachine07, 3539, 0.7);
```

```
bartMachine v2.4.0 for classification

k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
training data size: n = 332 and p = 7 
built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1500 post. samples 

split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       176.000        47.000        0.211
actual Yes       12.000        97.000        0.110
use errors        0.064         0.326        0.178

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


```

This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:

```js
cv = await bm.kFoldCv(X, y, {}, { kFolds: 10, seed: 1, numChains: 4, positiveClass: "No" });
const pNo = Array.from(cv.predictions.column(0));
const oosErrors = bm.classificationErrors(y.map((v) => v === "No"), pNo); // the counts, Brier score and log loss, by the engine as R's
const oosTable = confusionMatrix(oosErrors.counts);
check(3571, { table: oosTable.table.flat() });
console.log(oosTable.text);
const { brier_score: brierScore, log_loss: logLoss } = oosErrors;
check(3581, { brier_score: brierScore, log_loss: logLoss });
console.log({ brierScore: round(brierScore, 7), logLoss: round(logLoss, 7) });
```

```
               predicted No  predicted Yes  model errors
actual No           197.000         26.000         0.117
actual Yes           49.000         60.000         0.450
use errors            0.199          0.302         0.226
{ brierScore: 0.148596, logLoss: 0.4595751 }
```

Probabilities of "No" and class labels:

```js
const first2 = rows(X, [0, 1]);
const prob = await bartMachineCv.predict(first2), labels = await bartMachineCv.predictClass(first2);
check(3602, { prob });
check(3608, { labels });
console.log(round(prob, 3), labels);
```

```
[ 0.363, 0.902 ] [ 'Yes', 'No' ]
```

In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-R², and the p value is the share
of samples, again counting the model itself, with a *lower or equal* error. For `age`:

```js
const ageTest = await bm.covImportanceTest(X, y, { covariates: "age", positiveClass: "No", ...classification.best, seed: 1, numChains: 4 });
check(3631, { pval: ageTest.pValue });
console.log(round(ageTest.pValue, 3));
await ageTest.figure().save("images/permutation_test_age.png", { width: 600, height: 450 });
```

```
0.079
```

![age](images/permutation_test_age.png)

Its effect, controlling for the other predictors, is not significant at the 5% level (p = 8/101 ≈ 0.079): 7 of the 100 null samples, built without the
information in `age`, classify at least as well as the model. (R compares the errors after rounding them to three decimals, the JavaScript package
without rounding; they agree here.) Partial dependence is on the probit scale of the probability of "No", which falls with glucose roughly linearly:

```js
const glucose = [...new Set(bm.plots.PD_QUANTILES.map((p) => quantile(X.glu, p)))];
await (await bartMachineCv.pdPlot(X, "glu", glucose)).figure.save("images/pd_glu.png", { width: 600, height: 450 });
```

![glu](images/pd_glu.png)

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

```js
const ciPima = await bartMachineCv.calcCredibleIntervals(first2);
check(3679, { ci: [...ciPima.row(0), ...ciPima.row(1)] });
console.log(ciPima.toArrays().map((r) => round(r, 3)));
```

```
[ [ 0.106, 0.697 ], [ 0.698, 0.99 ] ]
```

`bartMachineGetPosterior` returns the draws of the probabilities.

Whether the probabilities mean what they say is checked by `checkCalibration` (see *Calibration* above). For classification it compares the predicted
probability of the target level with its observed share:

```js
const calibrationPima = await bartMachineCv.checkCalibration(X, { seed: 1 });
check(3698, { table: tableRows(calibrationPima) });
console.log(calibrationPima.text().trimEnd());
await calibrationPima.figure.save("images/calibration_pima.png", { width: 800, height: 600 });
```

```
  level     test statistic df   p_value   n
1    No location 0.1536027 NA 0.8779230 332
2    No   spread 0.8364503 NA 0.4029016 332
```

`location` compares the number of subjects with "No" with the sum of their probabilities, and `spread` is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.

![Calibration of the classification model](images/calibration_pima.png)

The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.

## More than two classes

R's vignette then shows a model of three classes, the `iris` data of R, which are not among the data of this vignette; the package has multiclass
classification (`bm.bartMachine` with a response of three or more classes, or `bm.bartMachineMulticlass`), but this example is left out. The package's
README shows such a model.

## Ordinal responses

R's vignette then models an ordered response of three or more levels, by a cumulative probit model (or a complementary log-log one) whose cutpoints
are drawn with the trees. The package fits it by `bm.bartMachineOrdinal`; for the example see R's vignette.

# Models built on the fits

bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. In JavaScript they are `bm.bartMachineCausal`, `bm.bartMachineSurvival`, `bm.bartMachineCompetingRisks`,
`bm.bartMachineRecurrent` and `bm.bartMachineHurdle`. They take the options of `bm.bartMachine` that set the prior and the chains (`numTrees`,
`numSamples`, `seed`, ...), with the same defaults (but the sparse prior, which is off for causal effects); as above, `numChains: 4` stands for R's 4
cores. Their results are objects under R's names, with a `Float64Array` for a vector and a `Matrix` for a matrix. Their files are version 3 of the
model file, which R reads too.

## Causal effects

The effects are estimated as Hill (2011) proposed: the response surface f(x, z) is a BART model with the treatment as one more covariate, every unit
is predicted under treatment and under control, and the differences f(xᵢ, 1) - f(xᵢ, 0) of the posterior draws are draws of the individual effects.
Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the
controls (ATC); they are averages over the units in the data, the conditional average effects of R's bartCause. The estimated propensity score as a
covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A binary response is fit
by classification (`binary: true`), and the effects are then differences of probabilities.

A binary treatment z whose effect grows with x₂, and a confounder x₁ that drives both the treatment and the response (500 rows drawn by R with
`set.seed(1)`, in `data/causal.csv`). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
propensity score is far from those of the other group are flagged (the rule "sd"):

```js
const causalData = readCsv(`${DATA}/causal.csv`);
let causal = await bm.bartMachineCausal({ x1: causalData.x1, x2: causalData.x2 }, causalData.z, causalData.y, { seed: 1, numChains: 4 });
const causalSummary = causal.summaryValues();
console.log(`n = ${causalSummary.num_units[0]} (${causalSummary.num_treated[0]} treated), propensity score as covariate: estimated`);
console.log(`overlap rule "sd" flags ${causalSummary.num_flagged[0]} units`);
const estimateRows = (e) => e.estimand.map((_, i) => [e.estimate[i], e.sd[i], e.lower[i], e.upper[i], e.n[i]]);
let causalEstimates = estimateRows(causal.estimates());
check(3929, { estimates: causalEstimates.flat(), treated: causalSummary.num_treated, flagged: causalSummary.num_flagged });
console.table(Object.fromEntries(["ATE", "ATT", "ATC"].map((name, i) => [name,
  { estimate: round(causalEstimates[i][0], 3), sd: round(causalEstimates[i][1], 4), lower: round(causalEstimates[i][2], 3),
    upper: round(causalEstimates[i][3], 3), n: causalEstimates[i][4] }])));
```

```
n = 500 (263 treated), propensity score as covariate: estimated
overlap rule "sd" flags 14 units
┌─────────┬──────────┬────────┬───────┬───────┬─────┐
│ (index) │ estimate │ sd     │ lower │ upper │ n   │
├─────────┼──────────┼────────┼───────┼───────┼─────┤
│ ATE     │ 1.278    │ 0.099  │ 1.091 │ 1.48  │ 500 │
│ ATT     │ 1.299    │ 0.1066 │ 1.08  │ 1.517 │ 263 │
│ ATC     │ 1.253    │ 0.107  │ 1.048 │ 1.464 │ 237 │
└─────────┴──────────┴────────┴───────┴───────┴─────┘
```

The effect of the treatment is 1 + x₂, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits; in JavaScript
`causal.estimates()` is an object of columns, here as a table with broom's names:

```js
check(3962, { tidy: causalEstimates.flat() });
console.table(["ATE", "ATT", "ATC"].map((term, i) => ({ term, estimate: causalEstimates[i][0], "std.error": causalEstimates[i][1],
  "conf.low": causalEstimates[i][2], "conf.high": causalEstimates[i][3], n: causalEstimates[i][4] })));
```

```
┌─────────┬───────┬────────────────────┬─────────────────────┬────────────────────┬────────────────────┬─────┐
│ (index) │ term  │ estimate           │ std.error           │ conf.low           │ conf.high          │ n   │
├─────────┼───────┼────────────────────┼─────────────────────┼────────────────────┼────────────────────┼─────┤
│ 0       │ 'ATE' │ 1.2775709283606138 │ 0.0989791887647064  │ 1.0906259809349597 │ 1.479518223833486  │ 500 │
│ 1       │ 'ATT' │ 1.2994313223989737 │ 0.10657319780381336 │ 1.0803693622164998 │ 1.5169097815012393 │ 263 │
│ 2       │ 'ATC' │ 1.2533123476345038 │ 0.1070153835340341  │ 1.048388484990331  │ 1.4642897246864042 │ 237 │
└─────────┴───────┴────────────────────┴─────────────────────┴────────────────────┴────────────────────┴─────┘
```

`causal.predict` gives the individual effects at new rows, and `causal.fitResults()` those at the training rows (`cate_mean`, `cate_lower`, ...).

Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause (`overlapRule: "sd"` or `"chisq"`), and are left out of
the averages with `excludeFlagged: true`.

The sparse prior (see *Informed prior information on covariates*), the default of the other models, is off here (`sparse: false`), in the model of the
response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the prior
can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at their
stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is large, so
set `sparse: true` if you expect one of the two. When treatment was more likely for units with a higher expected response, the default overestimated
absent and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.

| Average effect | Sparse prior | Bias | RMSE | Coverage | Found |
|---|---|---|---|---|---|
| 0 | off (default) | 0.025 (0.005) | 0.176 | 96.4% | 3.6% |
| | on | 0.016 (0.003) | 0.112 | 99.2% | 0.8% |
| 0.5 | off (default) | -0.010 (0.005) | 0.185 | 95.1% | 72.7% |
| | on | -0.060 (0.006) | 0.211 | 92.4% | 51.6% |
| 1.5 | off (default) | -0.019 (0.006) | 0.190 | 95.3% | 100.0% |
| | on | -0.014 (0.005) | 0.177 | 95.9% | 99.8% |

Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates (`calibration/causal/small_effects/` in the
repository).

**Checking the assumptions.** An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
covariates that the adjustment balances, and no unmeasured confounder. `checkCausalAssumptions` looks at the first two, and says for the third, which
no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average effect
(ATE), and the observed covariates as benchmarks:

```js
const assumptions = await causal.checkCausalAssumptions({ x1: causalData.x1, x2: causalData.x2 }, { seed: 1 });
const ate = assumptions.sensitivity[0];
check(4003, { balance: assumptions.balance.flatMap((t) => [t.difference, t.weighted_difference]) });
check(4012, { sensitivity: [ate.estimate, ate.lower, ate.strength_estimate, ate.strength_interval] });
check(4020, { benchmarks: assumptions.benchmarks.flatMap((t) => [t.difference, t.effect, t.bias]) });
showColumns(assumptions.balance, ["covariate", "difference", "weighted_difference"]);
console.log("");
showColumns([ate], ["estimate", "lower", "strength_estimate", "strength_interval"]);
console.log("");
showColumns(assumptions.benchmarks, ["covariate", "difference", "effect", "bias"]);
await assumptions.figures.sensitivity.save("images/causal_sensitivity.png", { width: 800, height: 600 });
```

```
covariate  difference weighted_difference
       x1 0.635299786         0.067878309
       x2 0.007213029        -0.002564045

estimate    lower strength_estimate strength_interval
1.277571 1.090626         0.8171452          0.754996

covariate  difference    effect        bias
       x1  0.60590574 0.5267472  0.61065203
       x2 -0.03204808 0.4425192 -0.02713443
```

The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
it is. Before weighting, the means of x₁ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves 0.07,
below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much its
response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations *and*
change the response by 0.75 standard deviations for each of its own. The observed x₁ has 0.61 and 0.53, so a confounder stronger than the strongest
observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.

![Sensitivity of the average effect to an unmeasured confounder](images/causal_sensitivity.png)

In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
points are the observed covariates.

## Bayesian causal forests

R's vignette goes on with the Bayesian causal forest of Hahn, Murray and Carvalho (2020), which models the response with one forest for the prognostic
part and another for the effect of the treatment, in one Gibbs sampler (R's `bart_machine_bcf`, and `bart_machine_causal(method = "bcf")`). The
package fits it by `bm.bartMachineBcf`, with R's draws; for the example see R's vignette.

## Survival times

Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them, form a grid t₁ < … <
t<sub>K</sub>. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then and 0
otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard h(tⱼ | x) = Φ(f(tⱼ, x)) without assuming
proportional hazards, and every posterior draw of f gives one of the survival function S(tⱼ | x) = ∏<sub>l ≤ j</sub> (1 - h(tₗ | x)).

The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like
`Pima.te`; as in R, the rows with a missing value in the five columns used are left out, and the event is `status == 2`. The model is a discrete-time
probit model on a grid of 20 times, with the time as a covariate:

<!-- helper -->
```js
const LUNG_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv";
const LUNG_SHA256 = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6";
const lungFile = `${DATA}/downloaded/lung.csv`;
if (!existsSync(lungFile)) {
  mkdirSync(`${DATA}/downloaded`, { recursive: true });
  const response = await fetch(LUNG_URL);
  if (!response.ok) throw new Error(`${LUNG_URL}: ${response.status}`);
  writeFileSync(lungFile, Buffer.from(await response.arrayBuffer()));
}
const lungDigest = createHash("sha256").update(readFileSync(lungFile)).digest("hex");
if (lungDigest !== LUNG_SHA256) throw new Error(`${LUNG_URL} has changed: SHA-256 ${lungDigest}, expected ${LUNG_SHA256}`);
const lungAll = readCsv(lungFile);
const lung = complete({ time: lungAll.time, status: lungAll.status, age: lungAll.age, sex: lungAll.sex, "ph.ecog": lungAll["ph.ecog"] });
```

```js
const lungX = { age: lung.age, sex: lung.sex, "ph.ecog": lung["ph.ecog"] };
const surv = await bm.bartMachineSurvival(lungX, lung.time, lung.status.map((v) => Number(v === 2)), { numTimePoints: 20, seed: 1, numThreads: 4 });
const curves = await surv.predict({ age: [62, 62], sex: [1, 2], "ph.ecog": [1, 1] }, { rmstHorizon: 365 });
const firstTimes = Array.from(curves.times.slice(0, 6));
const survivalRows = [0, 1].map((r) => range(0, 6).map((j) => curves.survival_mean.get(j, r)));
check(4129, { times: firstTimes, survival: survivalRows.flat() });
console.log(firstTimes.join(" "));
for (const row of survivalRows) console.log(round(row, 3).join(" "));
```

```
53 81 107 145 167 181
0.937 0.88 0.824 0.771 0.722 0.677
0.969 0.938 0.907 0.877 0.849 0.822
```

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:

```js
const medianRows = [0, 1].map((i) => [curves.median_estimate[i], curves.median_lower[i], curves.median_upper[i]]);
check(4144, { median: medianRows.flat() });
console.log(medianRows);
```

```
[ [ 284, 210, 363 ], [ 457, 301, 624 ] ]
```

The restricted mean survival time up to 365 days, the expected days alive in the first year:

```js
const rmstRows = [0, 1].map((i) => [curves.rmst_mean[i], curves.rmst_sd[i], curves.rmst_lower[i], curves.rmst_upper[i]]);
check(4152, { rmst: rmstRows.flat() });
console.log(rmstRows.map((r) => round(r, 1)));
```

```
[ [ 256, 15.2, 224.5, 286.2 ], [ 300.7, 15.4, 267.9, 327.9 ] ]
```

The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid
and over the whole grid (the last value, R's row `"average"`), by `surv.bartMachineHazardRatio`:

```js
const hr = await surv.bartMachineHazardRatio({ ...lungX, sex: lungX.sex.map(() => 2) }, { ...lungX, sex: lungX.sex.map(() => 1) });
const average = ["mean", "median", "lower", "upper"].map((name) => hr[name].at(-1));
check(4171, { average });
console.log(average);
```

```
[
  0.6695903976242923,
  0.6610069474565989,
  0.5015584977311477,
  0.8777567617551698
]
```

Women die at about two thirds of the rate of men.

**Checking the predictions.** `checkSurvivalPredictions` predicts every patient out of fold and compares with what happened:

```js
const followed = await surv.checkSurvivalPredictions(lungX, { seed: 1, plot: false });
const [concordance, ...brier] = followed.summary;
check(4184, {
  concordance: [concordance.estimate, concordance.lower, concordance.upper],
  brier: brier.map((t) => t.estimate),
  risk_groups: followed.riskGroups.flatMap((t) => [t.n, t.observed, t.expected, t.statistic, t.p_value]),
});
console.log(followed.text().trimEnd());
```

```
Survival predictions of 227 subjects (164 events), out of fold (5 folds)

summary:
             measure estimate lower upper
         concordance   0.6180 0.567 0.669
    integrated_brier   0.1751    NA    NA
 integrated_brier_km   0.1841    NA    NA
        scaled_brier   0.0491    NA    NA

risk groups:
            group   n observed expected statistic p_value
 1 (highest risk)  75       59     73.1   -1.7784  0.0753
                2  76       62     48.4    2.0491  0.0405
  3 (lowest risk)  76       43     42.9    0.0239  0.9809
              all 227      164    164.4   -0.0331  0.9736
```

The concordance index (Harrell, Lee and Mark 1996) is the share of the pairs of patients whose order the model predicts, where 0.5 is chance. The
Brier score, averaged over time and weighted for censoring (Graf et al. 1999), is 5% lower than that of the Kaplan-Meier curve as everyone's
prediction. So three covariates say something about survival in these data, but not much. The number of deaths is right on the whole, but the model
separates the risk groups somewhat too much: fewer deaths than expected at the highest risk and more in the middle. A plot shows the predicted curves
of the groups with their Kaplan-Meier curves. The function also takes regression models with right-censored times, but not competing risks or
recurrent events.

## Competing risks and recurrent events

Two models for events beyond a single survival time: events of several types, the first of which ends the time at risk, and events that can happen
again.

### Competing risks

The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
independent and their draws can be paired.

With causes 1, ..., C of the event (and 0 for censoring), a forest per cause c gives the probability of an event of cause c at each time for the
subjects at risk who had none of the events of causes 1, …, c - 1 there (as R's `bart_machine_competing_risks`); the cumulative incidence of each
cause follows. 400 subjects with two causes whose hazards grow with x₁ and x₂ (drawn by R with `set.seed(2)`). `predict` gives the cumulative
incidence of each cause, `incidence_mean`: a row per grid time, and a column per row of the new data and cause, cause after cause; we show the 5th,
10th and 15th grid times:

```js
const risksData = readCsv(`${DATA}/competing_risks.csv`);
const risks = await bm.bartMachineCompetingRisks({ x1: risksData.x1, x2: risksData.x2 }, risksData.time, risksData.cause, { numTimePoints: 15, seed: 1, numChains: 4 });
const risksPred = await risks.predict({ x1: [0.9, 0.1], x2: [0.1, 0.9] });
const at = [4, 9, 14];
const incidence = [0, 1].map((c) => [0, 1].map((r) => at.map((j) => risksPred.incidence_mean.get(j, 2 * c + r))));
check(4223, { times: at.map((j) => risksPred.times[j]), event_1: incidence[0].flat(), event_2: incidence[1].flat() });
incidence.forEach((table, c) => console.log(`event_${c + 1}`, at.map((j) => risksPred.times[j]), table.map((row) => round(row, 3))));
```

```
event_1 [ 0.6254740503495584, 1.617369458077312, 12.767438226146623 ] [ [ 0.332, 0.633, 0.814 ], [ 0.12, 0.223, 0.291 ] ]
event_2 [ 0.6254740503495584, 1.617369458077312, 12.767438226146623 ] [ [ 0.062, 0.112, 0.169 ], [ 0.267, 0.531, 0.7 ] ]
```

### Recurrent events

Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. Its running sum over the records of a subject is the expected number of events up to that time given the history.

200 subjects followed for 20 to 60 days, with events whose daily probability grows with x (drawn by R with `set.seed(3)`; the days of the events are
in `data/recurrent_events.csv`). The model is a probit model of the intensity on the person-days, with the time, the number of earlier events and the
time since the last as covariates; the expected numbers of events per subject follow:

```js
const subjects = readCsv(`${DATA}/recurrent.csv`);
const recurrentEvents = readCsv(`${DATA}/recurrent_events.csv`);
const eventTimes = subjects.x.map(() => []);
recurrentEvents.subject.forEach((s, i) => eventTimes[s - 1].push(recurrentEvents.time[i]));
const recurrent = await bm.bartMachineRecurrent({ x: subjects.x }, eventTimes, subjects.end_time, { seed: 1, numChains: 4 });
const expected = await recurrent.predict({ x: subjects.x }, eventTimes, subjects.end_time);
const recurrentRows = [0, 1, 2].map((i) => [subjects.x[i], subjects.end_time[i], eventTimes[i].length, expected.expected_mean[i], expected.expected_sd[i],
  expected.expected_lower[i], expected.expected_upper[i]]);
check(4260, { table: recurrentRows.flat() });
console.log(recurrentRows.map((r) => round(r, 3)));
```

```
[
  [
    0.168,    23,
        1, 0.828,
    0.161, 0.499,
    1.133
  ],
  [
    0.808,    29,
        2, 3.651,
    0.377, 2.955,
    4.391
  ],
  [
    0.385,    42,
        1, 2.121,
    0.393, 1.281,
    2.857
  ]
]
```

## Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model fits two forests, as in the two-part models of Linero et al. (2020): probit BART of whether
y > 0, with probability p(x), and BART regression of log y (the log scale is the default) on the rows with y > 0, with mean μ(x) and error variance σ².
Each pair of posterior draws gives a draw of the mean response p(x) exp(μ(x) + σ² / 2) and one from the posterior predictive distribution, which is
zero with probability 1 - p(x) and log-normal otherwise.

500 rows whose response is 0 with a probability that falls with x₁ (drawn by R with `set.seed(4)`):

```js
const hurdleData = readCsv(`${DATA}/hurdle.csv`);
const hurdle = await bm.bartMachineHurdle({ x1: hurdleData.x1, x2: hurdleData.x2 }, hurdleData.y, { seed: 1, numChains: 4 });
const h = await hurdle.predict({ x1: [0.1, 0.9], x2: [0.5, 0.5] });
const hurdleRows = [0, 1].map((i) => ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map((k) => h[k][i]));
check(4294, { summary: hurdleRows.flat() });
console.table(hurdleRows.map((r) => Object.fromEntries(["y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map((k, j) => [k, round(r[j], 3)]))));
console.log(`y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, which have a zero with probability ${h.prob_zero[0].toFixed(3)} and ${h.prob_zero[1].toFixed(3)}.`);
```

```
┌─────────┬───────┬──────────┬──────────┬──────────┬──────────┬───────────┬───────────────┐
│ (index) │ y_hat │ ci_lower │ ci_upper │ pi_lower │ pi_upper │ prob_zero │ positive_mean │
├─────────┼───────┼──────────┼──────────┼──────────┼──────────┼───────────┼───────────────┤
│ 0       │ 1.379 │ 0.589    │ 2.453    │ 0        │ 9.013    │ 0.745     │ 5.417         │
│ 1       │ 3.309 │ 2.354    │ 4.55     │ 0        │ 9.544    │ 0.192     │ 4.102         │
└─────────┴───────┴──────────┴──────────┴──────────┴──────────┴───────────┴───────────────┘
y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, which have a zero with probability 0.745 and 0.192.
```

`y_hat` is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows. The
probability of a zero falls from 0.745 to 0.192 between the two rows.

## Prior weights, constraints and missing values

The models add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector
with a weight per column of the covariates gives the added columns weight 1; `addedWeights` sets theirs too. An added column that no group of
`interactionConstraints` names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the covariates
and the hazard with time. A group may also name an added column, which then belongs to the groups that name it only. Missing values in the covariates
are handled by the trees as in plain models (Kapelner and Bleich 2015), in the propensity model and the person-time records too.

The options of the forests apply to every forest of a model: missing values in the covariates, prior weights and interaction constraints, which may
name the columns that the model adds (here `propensity_score` and `treatment`, numbered after the covariates). 500 rows with a constant effect of 1.5,
of which a quarter miss x₂ (drawn by R with `set.seed(5)`); with the treatment in a group of its own, the effect cannot depend on the covariates:

```js
const optionsData = readCsv(`${DATA}/wrapper_options.csv`);
causal = await bm.bartMachineCausal({ x1: optionsData.x1, x2: optionsData.x2 }, optionsData.z, optionsData.y,
  { seed: 1, numChains: 4, useMissingData: true, interactionConstraints: [["x1", "x2", "propensity_score"], ["treatment"]] });
causalEstimates = estimateRows(causal.estimates());
check(4337, { estimates: causalEstimates.flat() });
console.log(causalEstimates);
const cateMean = Array.from(causal.fitResults().cate_mean);
check(4355, { range: [Math.min(...cateMean), Math.max(...cateMean)] });
console.log(Math.min(...cateMean), Math.max(...cateMean));
```

```
[
  [
    1.4545380748367538,
    0.10769211761733567,
    1.247077075095752,
    1.6787268298137532,
    500
  ],
  [
    1.4545380748367538,
    0.10769211761733545,
    1.2470770750957476,
    1.6787268298137465,
    247
  ],
  [
    1.4545380748367538,
    0.1076921176173355,
    1.2470770750957467,
    1.6787268298137468,
    253
  ]
]
1.4545380748367531 1.4545380748367545
```

The individual effects are all the same.

# Calibration and other packages

R's vignette introduces here the other BART packages of R and summarizes a study that checks the accuracy and the calibration of the intervals of
bartMachine and of those packages. The study, which needs R and those packages, is in the repository's `calibration-report.md`.

# Interoperability

## Other languages

R's vignette moves the model of *Model persistence across sessions and languages* between languages: R saves it and writes the first four rows of its
data to `x_new.csv` with `write.csv`, which writes 15 significant digits, and every language predicts from that file the same four numbers, which
differ a little from those of the saved model above because the rows were rounded. Here the rows are written as `write.csv` writes them, and read
back, and the file saved above predicts them:
```js
const friedmanX = without(readCsv(`${DATA}/friedman_interactions_train.csv`), "y");
const csvPath = join(mkdtempSync(join(tmpdir(), "bart-")), "x_new.csv");
// R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE): 15 significant digits
const columnNames = Object.keys(friedmanX);
writeFileSync(csvPath, [columnNames.join(","), ...range(0, 4).map((i) => columnNames.map((n) => Number(friedmanX[n][i].toPrecision(15))).join(","))].join("\n") + "\n");
const demo = await bm.bartMachineLoad(path); // the file of bart_machine_save, from R or any other language
const yNew = await demo.predict(readCsv(csvPath));
check(5111, { y_hat: yNew });
console.log(round(yNew, 6));
```

```
[ 11.786411, 22.810381, 17.655042, 4.929971 ]
```

# Discussion

The package brings the engine of the R package to JavaScript, with the same models, the same numbers and the same files, in Node and in browsers. What
R adds on top of the engine is mostly a few lines of JavaScript, as this page shows. Every function of R's package has a counterpart in the package,
under R's name in the style of JavaScript; `bindings/LANGUAGES.md` in the repository lists them, and the few things that only R has, such as drawing
every tree to a file and the plots of `check_assumption_independence`.

The numbers of this document, compared with those of R's by `scripts/check_vignette.py`:
<!-- helper -->
```js
if (process.env.BARTMACHINE_VIGNETTE_NUMBERS) writeFileSync(process.env.BARTMACHINE_VIGNETTE_NUMBERS, JSON.stringify(NUMBERS));
```

## Future work

R's vignette ends with what is planned for bartMachine; the versions and their order are a plan and may change, and `ROADMAP.md` in the repository has
the details and the current state. New models will be optional: unless they are turned on, the engine keeps fitting the model described here. R's
package and those of the other languages already have quantile BART, errors from a Dirichlet-process mixture, and log-linear trees for counts and for
many classes. Soft splits are a research project. Predictions can already use a GPU, with a library that is built separately (`gpu/README.md` in the
repository); it is off by default, and models are always fitted on the CPU. Prebuilt libraries and tests on AMD and Apple GPUs are planned for version
2.5.0.



# Appendix

The appendix of R's vignette, "Sampling to Modify Tree Structure" (the grow, prune and change proposals and their Metropolis-Hastings ratios), is the
second part of [vignette_theory.md](vignette_theory.md).
