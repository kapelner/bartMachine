# bartmachine: the vignette in JavaScript

This is the counterpart, for the JavaScript package `bartmachine`, of the vignette of the R package bartMachine (Kapelner and Bleich 2016, *Journal of
Statistical Software* 70(4), <https://doi.org/10.18637/jss.v070.i04>, brought up to date for version 2.3.0). It has the same sections, data, settings
and seeds, with JavaScript code for Node. The engine is the same C++ code in both languages, so every number below equals the number that R's
vignette prints: `scripts/check_vignette.py` runs this document and compares them. Where the JavaScript package lacks a function of R's, the text
says so.

It is made from `docs/vignette.src.md` (edit that file, not this one) by `node scripts/build_vignette.mjs`, which runs every JavaScript block in order, in one module, and puts what
it printed below it, so the outputs are real. The figures are the package's own, rendered by the engine into PNG files.

The overview of BART (the model, its priors, the posterior and classification) and the appendix on the Metropolis-Hastings steps do not depend on the
language: they are in [vignette_theory.md](vignette_theory.md), copied from R's vignette with its mathematics. Read its first part, "Overview of
BART", before the features below; its second part, "Sampling to Modify Tree Structure", is the appendix.

## Introduction

Ensemble-of-trees methods such as random forests and stochastic gradient boosting are popular choices for forecasting in regression and
classification. Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) depart from them in that they rest on a Bayesian
probability model rather than a pure algorithm. bartMachine implements BART in C++, with many features for data analysis: credible and prediction
intervals, convergence diagnostics, variable importance and permutation tests, interaction detection, variable selection (Bleich et al. 2014),
informed priors on covariates, missing data (Kapelner and Bleich 2015), and models that are saved in a file that every language of the package reads.

`bartmachine` puts that engine into Node as a compiled addon, and into browsers as WebAssembly, with one API. Data are objects of columns, arrays of
records or rows of numbers; a column of strings is a factor, and `null`, `undefined` and `NaN` are missing values. Every call that computes returns a
promise and runs on a thread of Node's pool, so JavaScript goes on meanwhile.

```
npm install bartmachine        # once the package is on npm
```

To cite the package or this vignette, please cite the article above.

## Speed, threads and chains

The engine is parallelized with OpenMP: a model's Gibbs chains run on separate threads, and so do the blocks of records of predictions and
intervals, and the many models of cross-validation, the permutation tests and variable selection. Each chain draws `numSamples / numChains` (rounded
up) posterior samples after its own burn-in of `numBurnIn` iterations; the samples of all chains are pooled.

In R, the number of cores is set once for the session (`set_bart_machine_num_cores(4)`), and a model built without `num_chains` gets one chain per
core. In JavaScript every call that computes takes `numThreads` (by default the number of processors in Node; one thread in a browser), and the number
of chains is an option of the model, `numChains`, which is 1 unless given. **The number of threads never changes a result; the number of chains does.**
R's vignette runs on 4 cores, so every model below that R builds with its default number of chains is built here with `numChains: 4`, and the models
that R's functions build with one chain (the fold models of cross-validation for regression, and the models on permuted responses for variable
selection) get `numChains: 1`. With a `seed` and `numChains`, a model is the same on every machine, for any number of threads, and in every language.

An `AbortSignal` (`signal`) stops any long call, and `onProgress` can report on it or stop it. Models are freed by the garbage collector, or at once by
`free()`. R's `mem_cache_for_speed` is not an option of the engine, which no longer needs it.

# Features for regression

## Computing parameters

We load the package. The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`), written by R with 17 significant digits
so that every language reads the same numbers. JavaScript has no reader of CSV files of its own, so the first block has a short one, with the other
helpers of this document. The automobile data (from the UCI Machine Learning Repository, n = 201, first explored by Kibler et al. 1989) has 25
features and the log price of each car; we drop the rows with missing values for now (41 rows, retained later). R drops the levels of a factor that
no remaining row has; the package takes the levels of a column of strings from the values it has, so the remaining rows have only theirs.

```js
import { readFileSync, writeFileSync, existsSync, mkdirSync, mkdtempSync, statSync } from "node:fs";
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

const automobile = complete(readCsv(`${DATA}/automobile.csv`));
let y = automobile.log_price;
let X = without(automobile, "log_price");
console.log(bm.engineVersion(), Object.keys(X).length, "columns,", y.length, "rows");
```

```
2.3.0 24 columns, 160 rows
```

## Model building

The default hyperparameters follow Chipman et al. (2010): m = 50 trees, alpha = 0.95, beta = 2, k = 2, q = 0.9, nu = 3, the GROW / PRUNE / CHANGE
steps with probabilities 28% / 28% / 44%, 250 burn-in iterations and 1,000 posterior samples. `bm.defaultOptions()` lists them all.

```js
let bartMachine = await bm.fit(X, y, { seed: 1, numChains: 4 });
console.log(bartMachine.numTrees, "trees,", bartMachine.numSamples, "draws,", bartMachine.features.length, "features");
```

```
50 trees, 1000 draws, 41 features
```

R's `print` of a model summarizes it. The JavaScript model has the parts; the function `summary` below puts them together as R does: the estimate of
sigma^2 by ordinary least squares that sets the prior of sigma^2 (computed here as the engine computes it: least squares on the model's features with an
intercept, a missing value replaced by the mean of its column, and the variance of the residuals with divisor n - 1), the average of the sigma^2 draws
(by `bm.reduce`, the engine's sums and means, which add in R's order, so that the bits match),
their split R-hat over the chains, the in-sample errors, the t-test of zero mean of the residuals, and the Shapiro-Wilk test of their normality. The
package has no Shapiro-Wilk test of its own, but the figure of the errors (R's `check_bart_error_assumptions`) shows its p value, rounded to three
decimals, in its title; `summary` reads it from there.

```js
// The model's features as columns of numbers: numeric columns, a 0/1 column per level of a factor, and for missingIndicators one per column with
// missing values; a missing value is replaced by the mean of its column
function design(model, X) {
  const columns = {};
  for (const [name, v] of Object.entries(X)) {
    const levels = model.columns.find((c) => c.name === name)?.levels;
    if (levels) for (const level of levels) columns[`${name}_${level}`] = v.map((x) => (x === null ? null : Number(x === level)));
    else columns[name] = v;
    columns[`M_${name}`] = v.map((x) => Number(x === null));
  }
  return model.features.map((feature) => {
    const present = columns[feature].filter((x) => x !== null);
    return columns[feature].map((x) => (x === null ? mean(present) : x));
  });
}
// Least squares by modified Gram-Schmidt: the residuals of y on the intercept and the columns, leaving out the columns that the others explain
function olsResiduals(model, X, y) {
  const residual = Array.from(y);
  const basis = [];
  for (const column of [y.map(() => 1), ...design(model, X)]) {
    const v = Array.from(column);
    const size = Math.hypot(...v);
    for (const q of basis) {
      const dot = q.reduce((s, qi, i) => s + qi * v[i], 0);
      q.forEach((qi, i) => (v[i] -= dot * qi));
    }
    const left = Math.hypot(...v);
    if (left <= 1e-9 * size) continue;
    const q = v.map((x) => x / left);
    basis.push(q);
    const dot = q.reduce((s, qi, i) => s + qi * residual[i], 0);
    q.forEach((qi, i) => (residual[i] -= dot * qi));
  }
  return residual;
}
const variance = (v) => { const m = mean(v); return v.reduce((s, x) => s + (x - m) ** 2, 0) / (v.length - 1); };
// log Gamma (Lanczos) and the regularized incomplete beta function (continued fraction), for Student's t distribution
function logGamma(x) {
  const c = [676.5203681218851, -1259.1392167224028, 771.32342877765313, -176.61502916214059, 12.507343278686905, -0.13857109526572012,
    9.9843695780195716e-6, 1.5056327351493116e-7];
  x -= 1;
  let a = 0.99999999999980993;
  c.forEach((ci, i) => (a += ci / (x + i + 1)));
  const t = x + c.length - 0.5;
  return 0.5 * Math.log(2 * Math.PI) + (x + 0.5) * Math.log(t) - t + Math.log(a);
}
function betaIncomplete(x, a, b) {
  if (x > (a + 1) / (a + b + 2)) return 1 - betaIncomplete(1 - x, b, a);
  const front = Math.exp(Math.log(x) * a + Math.log(1 - x) * b - logGamma(a) - logGamma(b) + logGamma(a + b)) / a;
  let f = 1, c = 1, d = 0;
  for (let i = 0; i <= 300; i++) {
    const m = Math.floor(i / 2);
    const numerator = i === 0 ? 1 : i % 2 === 0 ? (m * (b - m) * x) / ((a + 2 * m - 1) * (a + 2 * m)) : -((a + m) * (a + b + m) * x) / ((a + 2 * m) * (a + 2 * m + 1));
    d = 1 + numerator * d; d = 1 / (Math.abs(d) < 1e-300 ? 1e-300 : d);
    c = 1 + numerator / c; c = Math.abs(c) < 1e-300 ? 1e-300 : c;
    f *= c * d;
    if (Math.abs(1 - c * d) < 1e-15) break;
  }
  return front * (f - 1);
}
// p value of the t-test that the mean is 0 (R's t.test)
function tTest(v) {
  const n = v.length, t = mean(v) / Math.sqrt(variance(v) / n);
  return betaIncomplete((n - 1) / (n - 1 + t * t), (n - 1) / 2, 0.5);
}

async function summary(model, X, y, line) {
  const yHat = await model.predict(X);
  const e = Array.from(y, (v, i) => v - yHat[i]);
  const { L1_err: L1, L2_err: L2, rmse: inSampleRmse, PseudoRsq } = bm.regressionErrors(y, yHat); // by the engine, as R's
  const r = model.convergence();
  const figure = await bm.plots.errorAssumptions(model, X, y);
  const shapiro3 = Number(figure.description[0].panels[0].title.match(/normality of residuals: ([\d.e-]+)/)[1]);
  const numbers = { sig_sq_est: variance(olsResiduals(model, X, y)), sigsq: bm.reduce(model.sigsqs(), { mean: true })[0], rhat: r.rhat, L1, L2, rmse: inSampleRmse,
    rsq: PseudoRsq, shapiro3, ttest: tTest(e) };
  check(line, numbers);
  console.log(`bartmachine for regression: n = ${y.length}, p = ${model.features.length}, ${model.numTrees} trees, ${model.samplerRecord().numChains} chains`);
  console.log(`sigsq est for y beforehand: ${numbers.sig_sq_est.toFixed(3)}`);
  console.log(`avg sigsq estimate after burn-in: ${numbers.sigsq.toFixed(5)}`);
  console.log(`split R-hat for sigsq: ${r.rhat.toFixed(3)}`);
  console.log(`in-sample statistics: L1 = ${L1.toFixed(2)}, L2 = ${L2.toFixed(2)}, rmse = ${numbers.rmse.toFixed(2)}, Pseudo-Rsq = ${numbers.rsq.toFixed(4)}`);
  console.log(`p-val for shapiro-wilk test of normality of residuals: ${shapiro3} (from the figure, three decimals)`);
  console.log(`p-val for zero-mean noise: ${numbers.ttest.toFixed(5)}`);
}

await summary(bartMachine, X, y, 599);
```

```
bartmachine for regression: n = 160, p = 41, 50 trees, 4 chains
sigsq est for y beforehand: 0.014
avg sigsq estimate after burn-in: 0.00756
split R-hat for sigsq: 1.259
in-sample statistics: L1 = 7.99, L2 = 0.64, rmse = 0.06, Pseudo-Rsq = 0.9792
p-val for shapiro-wilk test of normality of residuals: 0.037 (from the figure, three decimals)
p-val for zero-mean noise: 0.98717
```

The model has 41 features, as in R: the numeric columns and one indicator per level of each factor. The split R-hat above 1.01 says that the
chains disagree (see "Multiple chains and convergence diagnostics" below). Normality of the residuals is rejected at the 5% level (R prints its p
value with more digits, 0.00545); the next sections look at it more closely, for a better model.

Out-of-sample statistics come from k-fold cross-validation. `bm.crossValidate` returns the out-of-fold predictions of every point of a grid of
hyperparameters (here one point, the defaults), for a comparison by any loss. As R's `k_fold_cv`, it draws the folds from the seed; for a regression
R builds the fold models with one chain, so we give `numChains: 1`.

```js
// L1, L2, RMSE and pseudo-R^2, by the engine as R's
const errors = (y, yHat) => bm.regressionErrors(y, yHat);

let cv = await bm.crossValidate(X, y, {}, { numFolds: 10, seed: 1, numChains: 1 });
let oos = errors(y, cv.predictions.column(0));
check(651, { y_hat: cv.predictions.column(0), ...oos });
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

The pseudo-R^2 is lower out of sample than in sample, so the model overfits slightly (the training sets of cross-validation are also 10% smaller).
Folds can also be given, as `folds` (the fold of every row).

How the number of trees m affects the out-of-sample error is shown by `bm.rmseByNumTrees`, which builds models with each number of trees on random
splits of the data. R's figure was made with 200 replicates and up to 5,000 trees, which takes about an hour; below are the package's defaults (up
to 200 trees, 4 replicates), with R's settings for these models.

```js
mkdirSync("images", { recursive: true });
const rmses = await bm.rmseByNumTrees(X, y, undefined, { seed: 1, numChains: 4 });
await rmses.figure().save("images/rmse_by_num_trees.png");
```

![RMSE by number of trees](images/rmse_by_num_trees.png)

The error falls quickly up to about m = 50 and only slowly after that, which is why 50 is the default.

Other hyperparameters may help. R's `bartMachineCV` builds the model with the lowest out-of-fold RMSE (5 folds) over a grid that crosses
m in {50, 200}, k in {2, 3, 5} and (nu, q) in {(3, 0.90), (3, 0.99), (10, 0.75)}. The JavaScript package has no such function, but `crossValidate`
does the work: a grid can be a list of points, which pairs nu with q, and the winner is then fitted with `fit`. As in R, the folds come from the seed,
the fold models of a regression have one chain, and settings that differ only in (nu, q) share one model per fold whose draws are reweighted. The list
is in R's order (the number of trees varying fastest), so that ties go the same way.

```js
const NU_Q = [[3, 0.9], [3, 0.99], [10, 0.75]];

async function cvModel(X, y, { kCvs = [2, 3, 5], numTreesCvs = [50, 200], alphaCvs = [0.95], seed = 1, ...options } = {}) {
  const points = alphaCvs.flatMap((alpha) => kCvs.flatMap((k) => NU_Q.flatMap(([nu, q]) => numTreesCvs.map((numTrees) => ({ numTrees, nu, q, k, alpha })))));
  const cv = await bm.crossValidate(X, y, points, { numFolds: 5, seed, numChains: 1, ...options });
  const oosErrors = points.map((_, j) => rmse(cv.predictions.column(j), y));
  const best = oosErrors.indexOf(Math.min(...oosErrors));
  const cvStats = points.map((point, j) => ({ ...point, oosError: oosErrors[j] })).sort((a, b) => a.oosError - b.oosError);
  const model = await bm.fit(X, y, { seed, numChains: 4, ...points[best], ...options });
  return { model, best: points[best], cvStats };
}

let { model: bartMachineCv, best } = await cvModel(X, y);
check(737, { k: best.k, nu: best.nu, q: best.q, num_trees: best.numTrees });
console.log(best);
```

```
{ numTrees: 200, nu: 3, q: 0.99, k: 2, alpha: 0.95 }
```

The cross-validated model has more trees. Its in-sample errors are lower than those of the default model, and its out-of-sample errors are slightly
lower (this slightly favors it, as its hyperparameters were chosen on the same data):

```js
cv = await bm.crossValidate(X, y, {}, { numFolds: 10, seed: 1, numChains: 1, k: 2, nu: 3, q: 0.99, numTrees: 200 });
check(761, errors(y, cv.predictions.column(0)));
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

The hyperparameter alpha of the tree prior can be cross-validated too. Here we add the value 0.5, which favors smaller trees; the lowest
out-of-fold RMSE at each value of alpha:

```js
const { cvStats: cvStatsAlpha } = await cvModel(X, y, { alphaCvs: [0.5, 0.95] });
const lowest = [0.5, 0.95].map((alpha) => Math.min(...cvStatsAlpha.filter((s) => s.alpha === alpha).map((s) => s.oosError)));
check(776, { min_oos_error: lowest });
console.log({ "0.5": round(lowest[0], 7), "0.95": round(lowest[1], 7) });
```

```
{ '0.5': 0.136275, '0.95': 0.1283312 }
```

The default wins on these data. Each additional value multiplies the number of models built (here 36 points instead of 18). R's `bartMachineCV` can
also search ranges of hyperparameters at random, by successive halving or by Bayesian optimization (`search`); the JavaScript package has only the
grid. The options `sampleK`, which draws k along with the trees (by default for classification only), and the others of R's version 2.3.0 are options of `fit`.

Predictions are made with `predict`. Below are those for the first seven observations.

```js
const first7 = await bartMachineCv.predict(rows(X, range(0, 7)));
check(828, { y_hat: first7 });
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

The mean-centeredness of the noise is the t-test of the summary above. Normality and heteroskedasticity are assessed by a QQ plot and a plot of the
residuals against the fitted values (R's `check_bart_error_assumptions`); the title of the QQ plot has the p value of the Shapiro-Wilk test.

```js
await (await bm.plots.errorAssumptions(bartMachineCv, X, y)).save("images/error_assumptions.png", { width: 800, height: 1100 });
```

![Error assumptions](images/error_assumptions.png)

The Shapiro-Wilk test just does not reject normality at the 5% level (p = 0.06); the QQ plot shows a mild departure, mostly in the lower tail, and the
residual plot shows little evidence of heteroskedasticity.

R's `linearity_test` checks an assumption of the *linear* model: it fits a linear model, builds a BART model on its residuals and runs the omnibus
test of "Variable effects" on that model; if the residuals can be predicted from the predictors, the relationship is not linear. In JavaScript it is
two calls: the residuals of least squares on the model's features (the function above), and `bm.permutationTest` without columns, which permutes the
response. (R computes the residuals in its engine; the least squares here can differ from them in the last digits, which changes no number that is
shown.)

```js
const residuals = olsResiduals(bartMachine, X, y);
const linearity = await bm.permutationTest(X, residuals, { numPermutations: 100, seed: 1, numChains: 4 });
check(891, { pval: linearity.pValue });
console.log(linearity.pValue);
```

```
0.009900990099009901
```

None of the 100 models built on permuted residuals predicted them as well as the model of the actual residuals, which gives the smallest p value
possible with 100 permutations, 1/101. So a linear model misses part of the relationship between the features and the log price.

BART also requires convergence of its Gibbs sampler, which can be inspected visually:

```js
await bm.plots.convergenceDiagnostics(bartMachineCv).save("images/convergence_diagnostics.png", { width: 1200, height: 840 });
```

![Convergence diagnostics](images/convergence_diagnostics.png)

Top left: sigma^2 by iteration, the burn-in of the first chain and then the post-burn-in iterations of the four chains, with their average and a 95%
band. Top right: the share of accepted Metropolis-Hastings proposals across the trees, by iteration. Bottom: the average number of nodes and the average
depth of the trees, by iteration. Each plot seems to show a stationary process.

## Multiple chains and convergence diagnostics

The option `numChains` sets the number of chains. Each has its own burn-in of `numBurnIn` iterations and draws `numSamples / numChains` (rounded up)
samples, which are pooled. With `dispersedStarts: true`, each chain starts from trees drawn from the prior instead of from stumps. When the training
set is large, several chains with fewer draws each are preferable to one long chain (Tan, Brooks and Roy 2024).

We illustrate with the Friedman function of "Informed prior information on covariates" below, with n = 500 and p = 10 predictors, five of which are
noise. R draws the data with its own random numbers (`set.seed(12)`), which no other language has, so they are read from the file that R wrote.

```js
const friedman = readCsv(`${DATA}/friedman_chains.csv`);
const yFr = friedman.y, XFr = without(friedman, "y");
const bartMachineFr = await bm.fit(XFr, yFr, { numChains: 4, dispersedStarts: true, seed: 1 });
let c = bartMachineFr.convergence();
check(972, { sigsq_rhat: c.rhat, sigsq_ess_bulk: c.essBulk, sigsq_ess_tail: c.essTail });
console.log(`${bartMachineFr.samplerRecord().numChains} chains of ${bartMachineFr.numSamples / 4} post burn-in draws each`);
console.log(`sigsq  R-hat ${c.rhat.toFixed(3)}  ESS bulk ${c.essBulk.toFixed(0)}  ESS tail ${c.essTail.toFixed(0)}`);
```

```
4 chains of 250 post burn-in draws each
sigsq  R-hat 1.177  ESS bulk 16  ESS tail 42
```

`convergence()` gives the rank-normalized split R-hat and the bulk and tail effective sample sizes (ESS) of Vehtari et al. (2021) for the draws of
sigma^2 (for classification, of the number of leaves). R's `bart_machine_convergence_diagnostics` reports them also for the number of leaves and for
f(x) at 50 training rows, with Geweke's z-scores; the JavaScript package does not have that function. Here the chains clearly disagree: the default 250
burn-in iterations are not enough for chains that start far apart. A longer burn-in and longer chains are the remedy when R-hat is large. The plot
shows the slow descent of sigma^2 in the first chain:

```js
await bm.plots.convergenceDiagnostics(bartMachineFr).save("images/convergence_diagnostics_chains.png", { width: 1200, height: 840 });
```

![Convergence diagnostics of four dispersed chains](images/convergence_diagnostics_chains.png)

With `thin: k`, a chain runs k Gibbs iterations after burn-in for every draw it keeps, so the same number of draws covers a longer stretch of the
chain, at about k times the sampling time but the same memory and prediction time:

```js
const bartMachineThin = await bm.fit(XFr, yFr, { numChains: 4, dispersedStarts: true, thin: 20, seed: 1 });
c = bartMachineThin.convergence();
check(1086, { sigsq: [c.rhat, c.essBulk, c.essTail] });
console.log({ rhat: round(c.rhat, 2), essBulk: round(c.essBulk, 2), essTail: round(c.essTail, 2) });
```

```
{ rhat: 1.17, essBulk: 16.2, essTail: 68.51 }
```

R-hat fell from 1.17 to 1.11 and the effective sample sizes rose, with the same 1,000 draws. The chains still do not agree fully, so thinning does not
replace a longer burn-in. With `numWarmStart: 5`, the first 5 burn-in iterations draw every tree from the root down (He and Hahn 2023), a faster way to
a good start.

## Credible intervals and prediction intervals

The posterior draws give credible intervals for f(x), the conditional expectation, and, combined with the normal noise, prediction intervals for a
new response: the posterior predictive distribution is an equal mixture of normal distributions, one per posterior sample, and the interval has its
quantiles as ends. For the 100th observation of the training data:

```js
const row100 = rows(X, [99]);
const ci100 = await bartMachineCv.credibleIntervals(row100, { coverage: 0.95 });
const pi100 = await bartMachineCv.predictionIntervals(row100, { coverage: 0.95 });
check(1136, { ci: ci100.row(0) });
check(1144, { pi: pi100.row(0) });
console.log(round(ci100.row(0), 2), round(pi100.row(0), 2));
```

```
[ 8.75, 8.99 ] [ 8.66, 9.07 ]
```

Both return a `Matrix` with a row per observation and its lower and upper ends. The prediction interval is wider, since it includes the noise.
`posterior` returns the draws of f(x) themselves (rows x 1,000), from which any posterior summary can be computed.

How often the intervals contain their target can be checked when f is known. We use the model of the Friedman function above and 10,000 new
observations (drawn by R with `set.seed(13)`, read from its file), and plot the first 500:

```js
const test = readCsv(`${DATA}/friedman_intervals_test.csv`);
const yTest = test.y, fTest = test.f, XTest = without(test, "y", "f");
const covered = (ends, v) => mean(v.map((x, i) => Number(ends.get(i, 0) <= x && x <= ends.get(i, 1))));
const coverageCi = covered(await bartMachineFr.credibleIntervals(XTest), fTest);
const coveragePi = covered(await bartMachineFr.predictionIntervals(XTest), yTest);
check(1182, { coverage: coverageCi });
check(1189, { coverage: coveragePi });
console.log(coverageCi, coveragePi);
const first500 = rows(XTest, range(0, 500));
await (await bm.plots.yVsYhat(bartMachineFr, first500, fTest.slice(0, 500), { intervals: "credible", inSample: false })).save("images/y_vs_yhat_credible.png");
await (await bm.plots.yVsYhat(bartMachineFr, first500, yTest.slice(0, 500), { intervals: "prediction", inSample: false })).save("images/y_vs_yhat_prediction.png");
```

```
0.9733 0.9705
```

![Credible intervals against the true f(x)](images/y_vs_yhat_credible.png)
![Prediction intervals against the response](images/y_vs_yhat_prediction.png)

The 95% credible intervals contain the true f(x) for 95.46% of the new observations (first figure, whose horizontal axis is the true f(x)), and the 95%
prediction intervals contain the new response for 96.70% (second figure). Blue dots mark intervals that contain the value on the horizontal axis, red
crosses those that do not.

**Warning: use several chains for intervals.** With one chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data
sets of the Friedman function, 95% intervals from one chain contained the true f(x) only 89% of the time for n = 250 and 85% for n = 1,000, against 97%
with `numChains: 4` and the same total number of draws. Since `numChains` is 1 by default in JavaScript, give it whenever intervals matter.

## Variable importance

The inclusion proportion of a predictor is the share of all splitting rules of the posterior draws that split on it. `bm.varImportance` averages them
over several models (R's `investigate_var_importance`), with 20 trees each so that the predictors compete for the splits, and the options of the model:

```js
const modelOptions = { k: 2, nu: 3, q: 0.99, numChains: 4, seed: 1 };   // those of bartMachineCv, besides its number of trees
const importance = await bm.varImportance(X, y, { numReplicates: 20, ...modelOptions });
await importance.figure().save("images/var_importance.png", { width: 1200, height: 600 });
```

![Inclusion proportions](images/var_importance.png)

The segments atop the bars are 95% confidence intervals. Predictors with inclusion proportions of zero have only one value. With `countTrees: true`
(R's `type = "trees"`), the function instead counts, for each predictor, the trees that split on it at least once, so that predictors that trees split
on repeatedly count for less:

```js
const vi = await bm.varImportance(X, y, { countTrees: true, numReplicates: 5, ...modelOptions });
const top5 = Object.entries(vi.mean).sort((a, b) => b[1] - a[1]).slice(0, 5);
check(1312, { props: top5.map(([, v]) => v), names: top5.map(([name]) => name) });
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

The counts per posterior draw are `splitCounts()` of a model.

## Variable effects

Does x_j affect the response, controlling for the other variables? We record the pseudo-R^2 of the model, then permute the column x_j, which destroys
any relationship between it and y, build a model of the permuted data, and record its "null" pseudo-R^2. Repeating this gives a null distribution; the
p value is the share of the samples, the model's own counted with them, whose pseudo-R^2 is at least as large: if b of B are, p = (b + 1) / (B + 1)
(Phipson and Smyth 2010). For a set of covariates, their rows are permuted together, which keeps their collinearity (a factor's indicators are permuted
as a unit); permuting y instead tests all covariates at once (the omnibus test). The models of the null samples have the settings of the model that is
tested, including its number of chains:

```js
const top10 = ["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"];
const cvOptions = { ...modelOptions, numTrees: 200 };
const tests = {
  width: await bm.permutationTest(X, y, { columns: "width", ...cvOptions }),
  body_style: await bm.permutationTest(X, y, { columns: "body_style", ...cvOptions }),
  "the 10 most split-on": await bm.permutationTest(X, y, { columns: top10, ...cvOptions }),
  "all covariates": await bm.permutationTest(X, y, cvOptions),
};
check(1415, { pvals: Object.values(tests).map((t) => t.pValue) });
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

![width](images/permutation_test_1.png) ![body_style](images/permutation_test_2.png)
![the 10 most split-on](images/permutation_test_3.png) ![all covariates](images/permutation_test_4.png)

The bars are the pseudo-R^2 of the 100 null samples and the blue line that of the model. `width` has no significant effect (p = 0.98), even though it
is among the most important variables by inclusion proportions: this is an easy prediction problem with many collinear predictors, and when `width` is
permuted the model recovers its information from `length`, `curb_weight` and the other size-related predictors. `body_style` is not significant either
(p = 0.41). The ten most important variables together have an effect (p = 0.03), but not a strong one, because the statistic is the *in-sample*
pseudo-R^2, and a model of 200 trees fits its training data closely whatever its predictors are. A large p value is no proof that a variable is useless.
The omnibus test is significant (p < 0.01). R's `stop_alpha`, which ends a test early, is not in the JavaScript package.

## Partial dependence

The partial dependence function of Friedman (2001), f_j(x_j) = E over x_-j of f(x_j, x_-j), is estimated by the average prediction over the training
rows when x_j is set to a value in all of them; quantiles of the same average over the posterior draws give credible bands. As R's `pd_plot`, we
evaluate it at the 5%, 10%, 20%, ..., 90% and 95% quantiles of the predictor (`bm.plots.PD_QUANTILES`):

```js
for (const feature of ["horsepower", "stroke"]) {
  const values = [...new Set(bm.plots.PD_QUANTILES.map((p) => quantile(X[feature], p)))];
  await (await bm.plots.partialDependence(bartMachineCv, X, feature, values)).save(`images/pd_${feature}.png`, { width: 600, height: 450 });
}
const horsepower = [0.05, 0.95].map((p) => quantile(X.horsepower, p));
const pd = await bartMachineCv.partialDependence(X, "horsepower", horsepower);
const prices = Array.from(bm.reduce(pd, { ofRows: true, mean: true }), Math.exp); // the means over the draws, as R's (by the engine)
check(1505, { prices });
console.log(round(prices, -1));
```

```
[ 9390, 11580 ]
```

![horsepower](images/pd_horsepower.png) ![stroke](images/pd_stroke.png)

Over most of the range of `horsepower`, the price is predicted to rise by about $2,180 (from $9,390 to $11,580, the exponentials of the partial
dependence at the 5% and 95% quantiles), all else held constant. `stroke` has a very small, nonlinear effect. `partialDependence` returns the average for
every posterior draw (values x draws), for custom plots; R's `prop_data`, a random share of the rows, is a subset of the rows here.

## Incorporating missing data

With `useMissingData: true`, the trees send missing values left or right ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and
Bleich 2015), and `missingIndicators: true` adds an indicator of missingness for each column that has missing values. We now use all 201 cars:

```js
const automobileAll = readCsv(`${DATA}/automobile.csv`);
y = automobileAll.log_price;
X = without(automobileAll, "log_price");
bartMachine = await bm.fit(X, y, { useMissingData: true, missingIndicators: true, seed: 1, numChains: 4 });
console.log(`Missing data feature ON: n = ${y.length}, p = ${bartMachine.features.length}`);
await summary(bartMachine, X, y, 1562);
```

```
Missing data feature ON: n = 201, p = 50
bartmachine for regression: n = 201, p = 50, 50 trees, 4 chains
sigsq est for y beforehand: 0.016
avg sigsq estimate after burn-in: 0.00879
split R-hat for sigsq: 1.409
in-sample statistics: L1 = 10.90, L2 = 0.95, rmse = 0.07, Pseudo-Rsq = 0.9811
p-val for shapiro-wilk test of normality of residuals: 0.23 (from the figure, three decimals)
p-val for zero-mean noise: 0.94426
```

(For the least-squares estimate of sigma^2 in the summary, a missing value is replaced by the mean of its column, as the engine does.) There are 41 more
observations, and p has increased from 41 to 50. The nine new features are two levels of `engine_location` and two of `fuel_system` that appear only
in rows with missing values, and five indicators of missingness:

```js
const completeFeatures = (await bm.fit(without(complete(automobileAll), "log_price"), complete(automobileAll).log_price,
  { numSamples: 10, numBurnIn: 10, seed: 1 })).features;
const newFeatures = bartMachine.features.filter((f) => !completeFeatures.includes(f));
check(1592, { names: newFeatures });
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

Missing data are also handled in prediction, and missingness widens the credible intervals. For the rest of this section we use a model without the
indicators. Suppose that `curb_weight` and `symboling` were unavailable for the 20th car:

```js
bartMachine = await bm.fit(X, y, { useMissingData: true, seed: 1, numChains: 4 });
const xStar = rows(X, [19]);
let ciStar = await bartMachine.credibleIntervals(xStar);
check(1627, { ci: ciStar.row(0) });
console.log(round(ciStar.row(0), 2));
xStar.curb_weight = [null];
xStar.symboling = [null];
ciStar = await bartMachine.credibleIntervals(xStar);
check(1635, { ci: ciStar.row(0) });
console.log(round(ciStar.row(0), 2));
```

```
[ 8.62, 8.9 ]
[ 8.61, 9.31 ]
```

To impute missing values instead, do so before calling `fit`.

## Variable selection

The procedures of Bleich et al. (2014) compare the inclusion proportions of the features (averaged over 10 models of 20 trees) with their null
distribution over 100 models of permuted responses, by three rules: Local (each feature against its own null distribution), Global Max (against the
maximum over all features) and Global SE (against a band of its own null mean and standard deviation with a multiplier shared by all). As R, the models
of permuted responses get one chain, and the options of the model:

```js
const vs = await bm.selectVariables(X, y, { model: { useMissingData: true, seed: 1, numChains: 1 } });
const byShare = (names) => [...names].sort((a, b) => vs.inclusionProportions[b] - vs.inclusionProportions[a]);
check(1665, { names: byShare(vs.local) });
check(1672, { names: byShare(vs.globalMax) });
check(1678, { names: byShare(vs.globalSe) });
console.log(byShare(vs.local));
console.log(byShare(vs.globalMax));
console.log(byShare(vs.globalSe));
await vs.figure({ numPlot: 30 }).save("images/variable_selection.png", { width: 1200, height: 900 });
```

```
[ 'body_style_convertible', 'engine_type_l' ]
[]
[]
```

![Variable selection](images/variable_selection.png)

The top panel shows the Local rule: a feature is chosen (a solid dot) if its proportion exceeds its green threshold. The bottom panel shows the Global
Max threshold (red line) and the Global SE thresholds (blue); features chosen by Global SE only are stars. R's `var_selection_by_permute_cv`, which
chooses among the three rules by cross-validation, is not in the JavaScript package.

## Informed prior information on covariates

Covariates believed to influence the response can a priori be proposed more often for splitting rules (Bleich et al. 2014). We use the Friedman (1991)
function, y = 10 sin(pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + e with e normal with sigma = 1 (equation 1 of
[vignette_theory.md](vignette_theory.md) has the general model), with the five predictors that matter and 95 that do not, 500 observations for
training and 500 for testing (drawn by R with `set.seed(11)`). The weights are normalized internally into probabilities; the five true covariates get
ten times the weight of the others:

```js
const p = 5, p0 = 95;
const prior = [...Array(p).fill(10), ...Array(p0).fill(1)];
let train = readCsv(`${DATA}/friedman_informed_train.csv`);
let testData = readCsv(`${DATA}/friedman_informed_test.csv`);
y = train.y; X = without(train, "y");
let yTest2 = testData.y, XTest2 = without(testData, "y");

bartMachine = await bm.fit(X, y, { sparse: false, seed: 1, numChains: 4 });
const bartMachineInformed = await bm.fit(X, y, { covPriorVec: prior, sparse: false, seed: 1, numChains: 4 });
const rmseDefault = rmse(await bartMachine.predict(XTest2), yTest2), rmseInformed = rmse(await bartMachineInformed.predict(XTest2), yTest2);
check(1811, { rmse: rmseDefault });
check(1820, { rmse: rmseInformed });
console.log(rmseDefault, rmseInformed);
```

```
1.5705891833580345 1.247462207901768
```

A properly informed prior improves the out-of-sample predictions substantially. (Both fits fix the weights with `sparse: false`; see below for the
default.) Which predictors matter is often unknown. It can be learned: with `sparse: true`, the default since version 2.3.0 of the engine, the
weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on, and
`covPriorVec` gives their prior means:

```js
const bartMachineSparse = await bm.fit(X, y, { sparse: true, seed: 1, numChains: 4 });
const rmseSparse = rmse(await bartMachineSparse.predict(XTest2), yTest2);
check(1838, { rmse: rmseSparse });
console.log(rmseSparse);
```

```
1.2303993519948762
```

R also reports the posterior means of the weights (`bart_machine_sparse$fit$split_probs`), which single out the five predictors that matter; the
JavaScript model does not expose them. Their inclusion proportions tell the same story:

```js
console.log(Object.fromEntries(Object.entries(bartMachineSparse.inclusionProportions()).sort((a, b) => b[1] - a[1]).slice(0, 7).map(([name, v]) => [name, round(v, 3)])));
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

By default, the indicators of the levels of a factor share the weight of one column. With `factorOrders: 30`, every factor with more than two levels is
represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random sets of levels (as in
flexBART, Deshpande 2025).

## Interaction effect detection

Two variables interact in a tree, in bartMachine's definition, if one is split on below the other along a path from the root to a leaf; the counts are
summed over the trees and the posterior draws. `bm.interactions` averages them over several models (R's `interaction_investigator`). On the Friedman
function with 10 covariates (500 observations, drawn by R with `set.seed(12)`), averaged over 25 models of 20 trees:

```js
train = readCsv(`${DATA}/friedman_interactions_train.csv`);
y = train.y; X = without(train, "y");
bartMachine = await bm.fit(X, y, { seed: 1, numChains: 4 });
const interactions = await bm.interactions(X, y, { numReplicates: 25, seed: 1, numChains: 4 });
await interactions.figure({ numPlot: 10 }).save("images/interactions.png", { width: 1200, height: 600 });
```

![Interactions](images/interactions.png)

The interaction of x_1 and x_2 is the most important one and far ahead of all others: the model captures the single true interaction, the term
sin(pi x_1 x_2). The segments atop the bars are 95% confidence intervals; `interactions.mean` and `interactions.sd` have the numbers.

## Interaction constraints

The option `interactionConstraints` restricts which predictors may interact: a list of groups of columns (names, or numbers from 0 in JavaScript).
Below splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are
unconstrained, and a group of one predictor makes its effect additive. Allowing only the interaction of x_1 and x_2, and comparing with the default
model on 1,000 test observations:

```js
testData = readCsv(`${DATA}/friedman_interactions_test.csv`);
yTest2 = testData.y; XTest2 = without(testData, "y");
const bartMachineConstrained = await bm.fit(X, y, { interactionConstraints: [["X1", "X2"], ["X3"], ["X4"], ["X5"]], seed: 1, numChains: 4 });
const rmseFree = rmse(await bartMachine.predict(XTest2), yTest2), rmseConstrained = rmse(await bartMachineConstrained.predict(XTest2), yTest2);
check(1960, { rmse: rmseFree });
check(1971, { rmse: rmseConstrained });
console.log(rmseFree, rmseConstrained);
```

```
1.2183876365019883 1.1817426414450958
```

The noise predictors x_6, ..., x_10 belong to no group and remain unconstrained. Correct constraints improve the out-of-sample performance, as an
informed prior does.

## Split values from a grid

By default the split value of a rule is drawn from the distinct values of the predictor in the node. With `numCuts`, it is drawn from a grid of that
many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a linear
effect (drawn by R with `set.seed(2)`):

```js
const heavy = readCsv(`${DATA}/heavy_tailed_train.csv`), heavyTest = readCsv(`${DATA}/heavy_tailed_test.csv`);
const bartMachineDefault = await bm.fit(without(heavy, "y"), heavy.y, { seed: 2, numChains: 4 });
const bartMachineGrid = await bm.fit(without(heavy, "y"), heavy.y, { numCuts: 100, seed: 2, numChains: 4 });
const rmseNoGrid = rmse(await bartMachineDefault.predict(without(heavyTest, "y")), heavyTest.y);
const rmseGrid = rmse(await bartMachineGrid.predict(without(heavyTest, "y")), heavyTest.y);
check(1997, { rmse: rmseNoGrid });
check(2013, { rmse: rmseGrid });
console.log(rmseNoGrid, rmseGrid);
```

```
42.26120573106561 36.351886057144505
```

The RMSE here is dominated by a few extreme observations; for predictors without heavy tails the grid is neutral or slightly worse, so it is not the
default.

## Additions to the sampler

R's vignette next shows the additions to the sampler of version 2.3.0: a linear part and random intercepts, censored responses, ordinal responses,
heteroskedastic BART and Bayesian causal forests. The bindings do not wrap them yet, so they are left out here: each is a subsection of R's
vignette ("A Linear Part and Random Intercepts", "Censored Responses", "Ordinal Responses", "Heteroskedastic BART", "Bayesian Causal Forests").

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior of the sum of trees, so models built on the same data can differ somewhat.
Averaging the predictions of several models is a simple way to average over such modes (several chains do this within one model). R's
`bartMachineArr` builds `R` models (10 by default) with the settings of a given model; `bm.fitArray` builds the same models from the data and the
options, the first being the model of `bm.fit`, and `bm.averagePrediction` averages their predictions as R's `predict_bartMachineArr`. On the Friedman
data with 10 covariates and the 1,000 test observations of "Interaction constraints":

```js
const arrTrain = readCsv(`${DATA}/friedman_interactions_train.csv`), arrTest = readCsv(`${DATA}/friedman_interactions_test.csv`);
const bartMachineArr = await bm.fitArray(without(arrTrain, "y"), arrTrain.y, 10, { seed: 1, numChains: 4 }); // R's bartMachineArr(bart_machine, R = 10)
const yHatArr = await bm.averagePrediction(bartMachineArr, without(arrTest, "y"));
const rmseArr = Math.sqrt(mean(Array.from(yHatArr, (v, i) => (v - arrTest.y[i]) ** 2)));
check(2285, { rmse: rmseArr });
console.log(rmseArr);
```

```
1.1877949535404637
```

The RMSE is lower than that of the single model (above), at ten times the cost.

## Saving models, and reading them in every language

A model is saved in the engine's own file format, which every language of bartMachine reads: R with `bart_machine_load` (and writes with
`bart_machine_save`), and the packages for Python, Ruby, MATLAB, Julia and the others. For the same data, options and seed every language writes the
same bytes, and a loaded model predicts bit for bit as the saved one did. This is the counterpart of R's "Model persistence" and "Backwards
compatibility" sections (R's `saveRDS` and its own export format concern R alone). `toBytes()` and `fromBytes()` do the same without a file, e.g. in a
browser.

```js
bartMachine = await bm.fit(X, y, { seed: 1, numChains: 4 }); // R's bartMachine(X, y, seed = 1), on the Friedman data above
const path = join(mkdtempSync(join(tmpdir(), "bart-")), "bart_demo.bart");
await bartMachine.save(path); // R's bart_machine_save(bart_machine, "bart_demo.bart")
const loaded = await bm.load(path); // R's bart_machine_load("bart_demo.bart"), in this or any other language
const first4 = await loaded.predict(rows(X, range(0, 4)));
const size = statSync(path).size / 1e6;
const original4 = await bartMachine.predict(rows(X, range(0, 4)));
const sameBits = first4.every((v, i) => v === original4[i]);
check(2319, { y_hat: first4 });
check(2396, { size, same: Number(sameBits) });
console.log(round(first4, 6), size, sameBits);
```

```
[ 11.793451, 22.800002, 17.371068, 4.943553 ] 1.29143 true
```

The training data are the Friedman data above (n = 500, p = 10); the file is that of R, byte for byte, and its size is R's. The file has the trees,
the sigma^2 draws and how new data are made into the model's features; it has neither the training data nor the labels of the classes of a classification (give them to `load`). A loaded model predicts
and gives intervals, but functions that need the training data, and the plots of the sampler's record, need the model to be fitted again.

## Reproducibility

The option `seed` makes a model reproducible. Each chain has its own stream of the xoshiro256++ generator (Blackman and Vigna 2021) started from the
seed. With `numChains` given, a seeded model is identical for any number of threads: its draws, predictions, intervals and probabilities are the same.
The seed also determines everything that the functions of many models draw: folds, permutations, replicates.

```js
const bm4 = await bm.fit(X, y, { numChains: 4, seed: 1, numThreads: 4 });
const bm1 = await bm.fit(X, y, { numChains: 4, seed: 1, numThreads: 1 });
const p4 = await bm4.predict(X), p1 = await bm1.predict(X);
const same = p4.every((v, i) => v === p1[i]);
check(2480, { same });
console.log(same);
```

```
true
```

Without a seed, models get a random seed and differ from run to run. A model with a given seed is the same on every platform and in every language.

# Features for classification

The data are the 332 Pima women of `Pima.te` (R package MASS), of whom 109 were diagnosed with diabetes, with seven continuous predictors. MASS is
under the GPL, so the data are not copied into this repository: the code downloads them from the Rdatasets collection the first time and checks that
they are the very data that R's vignette uses.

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

Building a classification model has the same parameters except q and nu, since there is no sigma^2. In R, the probabilities are those of the first
level of the response factor, "No", the *target*; in JavaScript, those of the second class in sorted order unless `positiveClass` says otherwise, so we
give `positiveClass: "No"`. Since version 2.3.0 a classification draws k along with the trees by default (`sampleK`), so every model finds its own k, and R's `bartMachineCV`
for classification keeps k = 2 as the start and chooses m in {50, 200} by the out-of-fold Brier score (the
mean squared difference between the predicted probability and the 0/1 outcome); its fold models have one chain per core (4).

```js
async function cvModelClassification(X, y, { kCvs = [2], numTreesCvs = [50, 200], seed = 1, ...options } = {}) {
  const points = kCvs.flatMap((k) => numTreesCvs.map((numTrees) => ({ numTrees, k })));
  const cv = await bm.crossValidate(X, y, points, { numFolds: 5, seed, numChains: 4, ...options });
  const target = y.map((v) => v === options.positiveClass);
  const brier = points.map((_, j) => bm.classificationErrors(target, cv.predictions.column(j)).brier_score);
  const best = brier.indexOf(Math.min(...brier));
  const cvStats = points.map((point, j) => ({ ...point, oosError: brier[j] })).sort((a, b) => a.oosError - b.oosError);
  return { model: await bm.fit(X, y, { seed, numChains: 4, ...points[best], ...options }), best: points[best], cvStats };
}

const classification = await cvModelClassification(X, y, { positiveClass: "No" });
bartMachineCv = classification.model;
check(2533, { k: classification.best.k, num_trees: classification.best.numTrees });
console.log(classification.best);
```

```
{ numTrees: 50, k: 2 }
```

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

async function summaryClassification(model, X, y, line, threshold = 0.5) {
  const { counts } = bm.classificationErrors(y.map((v) => v === "No"), await model.predict(X), { probRule: threshold });
  const { table, text } = confusionMatrix(counts);
  check(line, { rhat: model.convergence().rhat, table: table.flat() });
  console.log(`bartmachine for classification: n = ${y.length}, p = ${model.features.length}, ${model.numTrees} trees, ${model.samplerRecord().numChains} chains`);
  console.log(`split R-hat for num leaves: ${model.convergence().rhat.toFixed(3)}`);
  console.log(text);
}

await summaryClassification(bartMachineCv, X, y, 2544);
```

```
bartmachine for classification: n = 332, p = 7, 50 trees, 4 chains
split R-hat for num leaves: 1.090
               predicted No  predicted Yes  model errors
actual No           212.000         11.000         0.049
actual Yes           36.000         73.000         0.330
use errors            0.145          0.131         0.142
```

For classification, R-hat is computed on the number of leaves. The out-of-fold Brier score of each point of the grid:

```js
check(2571, { table: classification.cvStats.flatMap((s) => [s.k, s.numTrees, s.oosError]) });
console.log(classification.cvStats.map((s) => ({ k: s.k, numTrees: s.numTrees, oosError: round(s.oosError, 4) })));
```

```
[
  { k: 2, numTrees: 50, oosError: 0.1559 },
  { k: 2, numTrees: 200, oosError: 0.1569 }
]
```

A response of the numbers 0 and 1 is a regression unless `classification: true` is given; strings and booleans are
classes.

The threshold of the probability of the target above which it is predicted (R's `prob_rule_class`) is the option `threshold` of `predictClass`. The
model above makes many errors for the true "Yes". Raising the threshold for predicting "No" predicts "Yes" more often; R builds a new model with its
default settings for it (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`), and so do we:

```js
const bartMachine07 = await bm.fit(X, y, { positiveClass: "No", seed: 1, numChains: 4 });
await summaryClassification(bartMachine07, X, y, 2609, 0.7);
```

```
bartmachine for classification: n = 332, p = 7, 50 trees, 4 chains
split R-hat for num leaves: 1.090
               predicted No  predicted Yes  model errors
actual No           177.000         46.000         0.206
actual Yes           13.000         96.000         0.119
use errors            0.068          0.324         0.178
```

This lowers the error for the "Yes" class, at the expense of the "No" class; the threshold can be cross-validated for the objective at hand.
Out-of-sample statistics by 10-fold cross-validation (R builds the fold models of a classification with one chain per core):

```js
cv = await bm.crossValidate(X, y, {}, { numFolds: 10, seed: 1, numChains: 4, positiveClass: "No" });
const pNo = Array.from(cv.predictions.column(0));
const oosErrors = bm.classificationErrors(y.map((v) => v === "No"), pNo); // the counts, Brier score and log loss, by the engine as R's
const oosTable = confusionMatrix(oosErrors.counts);
check(2639, { table: oosTable.table.flat() });
console.log(oosTable.text);
const { brier_score: brierScore, log_loss: logLoss } = oosErrors;
check(2649, { brier_score: brierScore, log_loss: logLoss });
console.log({ brierScore: round(brierScore, 7), logLoss: round(logLoss, 7) });
```

```
               predicted No  predicted Yes  model errors
actual No           199.000         24.000         0.108
actual Yes           46.000         63.000         0.422
use errors            0.188          0.276         0.211
{ brierScore: 0.1504092, logLoss: 0.4653977 }
```

Both probabilities (of the target "No") and labels can be predicted:

```js
const first2 = rows(X, [0, 1]);
const prob = await bartMachineCv.predict(first2), labels = await bartMachineCv.predictClass(first2);
check(2670, { prob });
check(2676, { labels });
console.log(round(prob, 3), labels);
```

```
[ 0.41, 0.892 ] [ 'Yes', 'No' ]
```

In the covariate tests of "Variable effects", the statistic is now the share misclassified, and the p value is the share of the samples, the model
counted with them, with a *lower or equal* error. For `age`:

```js
const ageTest = await bm.permutationTest(X, y, { columns: "age", positiveClass: "No", ...classification.best, seed: 1, numChains: 4 });
check(2698, { pval: ageTest.pValue });
console.log(round(ageTest.pValue, 3));
await ageTest.figure().save("images/permutation_test_age.png", { width: 600, height: 450 });
```

```
0.01
```

![age](images/permutation_test_age.png)

The effect of `age` is not significant at the 5% level, although it comes close. (R compares the errors after rounding them to three decimals, the
JavaScript package without rounding; they agree here.) Partial dependence is now on the probit scale of the probability of the target:

```js
const glucose = [...new Set(bm.plots.PD_QUANTILES.map((p) => quantile(X.glu, p)))];
await (await bm.plots.partialDependence(bartMachineCv, X, "glu", glucose)).save("images/pd_glu.png", { width: 600, height: 450 });
```

![glu](images/pd_glu.png)

As glucose increases, the probit of "No" (not having diabetes) decreases roughly linearly. Credible intervals are on the probability scale of the
target; prediction intervals do not exist for classification:

```js
const ciPima = await bartMachineCv.credibleIntervals(first2);
check(2746, { ci: [...ciPima.row(0), ...ciPima.row(1)] });
console.log(ciPima.toArrays().map((r) => round(r, 3)));
```

```
[ [ 0.136, 0.737 ], [ 0.712, 0.99 ] ]
```

`posterior` returns the draws of the probabilities.

## More than two classes

A response with three or more classes makes a model of three or more classes (`bm.fit` with such a response, or `bm.fitMulticlass`), with R's methods
`"sequential"`, `"probit_independent"` (the default) and `"probit"`. R's example draws a training sample of the iris data with R's random numbers
(`sample(150, 100)` after `set.seed(1)`), which no other language can draw, and the repository does not hold that sample, so it is not repeated here;
the package's README shows such a model.

# Models built on the fits

Version 2.3.0 adds five models that are built from the regression and classification models of the previous sections: causal effects of a treatment,
survival times, competing risks, recurrent events, and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART
models to them and summarizes their posterior draws. All of this is done by the C++ engine, so the same models are in every language that the engine
is bound to: in JavaScript `bm.fitCausal`, `bm.fitSurvival`, `bm.fitCompetingRisks`, `bm.fitRecurrent` and `bm.fitHurdle`. They take the options of
`bm.fit` that set the prior and the chains (`numTrees`, `numSamples`, `seed`, ...), with the same defaults; as above, `numChains: 4` stands for R's 4
cores. Their results are objects under R's names, with a `Float64Array` for a vector and a `Matrix` for a matrix. Prior weights of the covariates,
interaction constraints and missing covariate values work as in `bm.fit` (the last subsection). R draws the data of its examples with its random
numbers; the repository has them as CSV files.

## Causal effects of a treatment

`bm.fitCausal` estimates the effect of a binary treatment z on a response as Hill (2011) proposed. The response surface f(x, z) is a BART model with
the treatment as one more covariate. Every unit is predicted under treatment and under control, and the differences f(x_i, 1) - f(x_i, 0) of the
posterior draws are draws of the individual (conditional) effects. Their averages over all units, the treated and the controls are draws of the
average effect (ATE), the average effect on the treated (ATT) and on the controls (ATC); they are averages over the units in the data. By default a
probit BART model of the treatment is fit first, and its posterior mean, the estimated propensity score, becomes a covariate of the response model,
which protects against the confounding that the regularization of the trees can cause (Hahn et al. 2020). A binary response is fit by classification,
and the effects are then differences of probabilities. The data are R's (`set.seed(1)`, n = 500):

```js
const causalData = readCsv(`${DATA}/causal.csv`);
let causal = await bm.fitCausal({ x1: causalData.x1, x2: causalData.x2 }, causalData.z, causalData.y, { seed: 1, numChains: 4 });
const causalSummary = causal.summary();
console.log(`n = ${causalSummary.num_units[0]} (${causalSummary.num_treated[0]} treated), propensity score as covariate: estimated`);
console.log(`overlap rule "sd" flags ${causalSummary.num_flagged[0]} units`);
const estimateRows = (e) => e.estimand.map((_, i) => [e.estimate[i], e.sd[i], e.lower[i], e.upper[i], e.n[i]]);
let causalEstimates = estimateRows(causal.estimates());
check(2927, { estimates: causalEstimates.flat(), treated: causalSummary.num_treated, flagged: causalSummary.num_flagged });
console.table(Object.fromEntries(["ATE", "ATT", "ATC"].map((name, i) => [name,
  { estimate: round(causalEstimates[i][0], 3), sd: round(causalEstimates[i][1], 4), lower: round(causalEstimates[i][2], 3),
    upper: round(causalEstimates[i][3], 3), n: causalEstimates[i][4] }])));
```

```
n = 500 (263 treated), propensity score as covariate: estimated
overlap rule "sd" flags 7 units
┌─────────┬──────────┬────────┬───────┬───────┬─────┐
│ (index) │ estimate │ sd     │ lower │ upper │ n   │
├─────────┼──────────┼────────┼───────┼───────┼─────┤
│ ATE     │ 1.299    │ 0.1027 │ 1.092 │ 1.498 │ 500 │
│ ATT     │ 1.307    │ 0.1097 │ 1.089 │ 1.517 │ 263 │
│ ATC     │ 1.29     │ 0.1082 │ 1.081 │ 1.509 │ 237 │
└─────────┴──────────┴────────┴───────┴───────┴─────┘
```

`causal.fitResults()` holds the posterior mean, standard deviation and credible interval of every unit's effect (`cate_mean`, ...) and their draws
(`cate_draws`); `causal.predict` gives them at new covariates. Where treated and control units do not overlap, a unit's counterfactual prediction is an
extrapolation and its posterior is much wider than that of its factual prediction. Units are flagged by the rules of Hill and Su (2013)
(`overlapRule: "sd"` or `"chisq"`), and are left out of the averages with `excludeFlagged: true`. R's `generics::tidy` gives the estimates as a data
frame; in JavaScript `causal.estimates()` is an object of columns, here as a table with broom's names:

```js
check(2960, { tidy: causalEstimates.flat() });
console.table(["ATE", "ATT", "ATC"].map((term, i) => ({ term, estimate: causalEstimates[i][0], "std.error": causalEstimates[i][1],
  "conf.low": causalEstimates[i][2], "conf.high": causalEstimates[i][3], n: causalEstimates[i][4] })));
```

```
┌─────────┬───────┬────────────────────┬─────────────────────┬────────────────────┬────────────────────┬─────┐
│ (index) │ term  │ estimate           │ std.error           │ conf.low           │ conf.high          │ n   │
├─────────┼───────┼────────────────────┼─────────────────────┼────────────────────┼────────────────────┼─────┤
│ 0       │ 'ATE' │ 1.2988563412638998 │ 0.1027012160159536  │ 1.0918514124683187 │ 1.498197065629248  │ 500 │
│ 1       │ 'ATT' │ 1.3071589958426102 │ 0.10966294982936617 │ 1.0890611304154179 │ 1.5169824447908606 │ 263 │
│ 2       │ 'ATC' │ 1.2896428469423717 │ 0.10816047901472291 │ 1.080963073960889  │ 1.5093326525026722 │ 237 │
└─────────┴───────┴────────────────────┴─────────────────────┴────────────────────┴────────────────────┴─────┘
```

## Survival times

`bm.fitSurvival` fits survival times in discrete time (Sparapani et al. 2016). The distinct times, or `numTimePoints` quantiles of them, form a grid
t_1 < ... < t_K. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then and 0
otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard h(t_j | x) = Phi(f(t_j, x)) without
assuming proportional hazards, and every posterior draw of f gives one of the survival function S(t_j | x) = prod over l <= j of (1 - h(t_l | x)). We
use the lung cancer data of the R package survival, which is under the LGPL: as `Pima.te`, they are downloaded from the Rdatasets collection the first
time and checked to be the very data of R's vignette.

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
const lungX = { age: lung.age, sex: lung.sex, "ph.ecog": lung["ph.ecog"] };
const surv = await bm.fitSurvival(lungX, lung.time, lung.status.map((v) => Number(v === 2)), { numTimePoints: 20, seed: 1, numChains: 4 });
const curves = await surv.predict({ age: [62, 62], sex: [1, 2], "ph.ecog": [1, 1] }, { horizon: 365 });
const firstTimes = Array.from(curves.times.slice(0, 6));
const survivalRows = [0, 1].map((r) => range(0, 6).map((j) => curves.survival_mean.get(j, r)));
check(3008, { times: firstTimes, survival: survivalRows.flat() });
console.log(firstTimes.join(" "));
for (const row of survivalRows) console.log(round(row, 3).join(" "));
```

```
53 81 107 145 167 181
0.939 0.881 0.828 0.775 0.724 0.679
0.97 0.939 0.911 0.88 0.851 0.824
```

```js
const medianRows = [0, 1].map((i) => [curves.median_estimate[i], curves.median_lower[i], curves.median_upper[i]]);
check(3023, { median: medianRows.flat() });
console.log(medianRows);
```

```
[ [ 284, 210, 363 ], [ 457, 332, 624 ] ]
```

```js
const rmstRows = [0, 1].map((i) => [curves.rmst_mean[i], curves.rmst_sd[i], curves.rmst_lower[i], curves.rmst_upper[i]]);
check(3031, { rmst: rmstRows.flat() });
console.log(rmstRows.map((r) => round(r, 1)));
```

```
[ [ 257.5, 15.6, 226.9, 287 ], [ 301.4, 14.5, 271.4, 328.3 ] ]
```

The rows are the posterior survival curves of a man and a woman of 62, their median survival times in days with 95% credible intervals, and their
restricted mean survival times over the first year. `surv.hazardRatio` gives the posterior of the ratio of the average hazards of two sets of
covariates at every grid time and, last, of the hazards summed over the grid (R's row `"average"`). With every patient's sex set to female and to male:

```js
const hr = await surv.hazardRatio({ ...lungX, sex: lungX.sex.map(() => 2) }, { ...lungX, sex: lungX.sex.map(() => 1) });
const average = ["mean", "median", "lower", "upper"].map((name) => hr[name].at(-1));
check(3050, { average });
console.log(average);
```

```
[
  0.6878696377973924,
  0.6786875498027725,
  0.5031516439334676,
  0.9258532979479079
]
```

## Competing risks and recurrent events

`bm.fitCompetingRisks` takes an event code 0 for a censored time and 1, ..., C for the type of event (Sparapani et al. 2020). Model c fits the
probability of event c at a grid time for subjects at risk that had none of the events 1, ..., c - 1 then. The likelihood is a product over the models,
so their posteriors are independent and their draws can be paired. `predict` adds the cumulative incidence of each type of event, `incidence_mean`: a
row per grid time, and a column per row of the new data and type of event, type after type. In R's simulation (`set.seed(2)`) the rate of event 1
grows with x_1 and that of event 2 with x_2; we show the 5th, 10th and 15th grid times:

```js
const risksData = readCsv(`${DATA}/competing_risks.csv`);
const risks = await bm.fitCompetingRisks({ x1: risksData.x1, x2: risksData.x2 }, risksData.time, risksData.cause, { numTimePoints: 15, seed: 1, numChains: 4 });
const risksPred = await risks.predict({ x1: [0.9, 0.1], x2: [0.1, 0.9] });
const at = [4, 9, 14];
const incidence = [0, 1].map((c) => [0, 1].map((r) => at.map((j) => risksPred.incidence_mean.get(j, 2 * c + r))));
check(3072, { times: at.map((j) => risksPred.times[j]), event_1: incidence[0].flat(), event_2: incidence[1].flat() });
incidence.forEach((table, c) => console.log(`event_${c + 1}`, at.map((j) => risksPred.times[j]), table.map((row) => round(row, 3))));
```

```
event_1 [ 0.6254740503495584, 1.617369458077312, 12.767438226146623 ] [ [ 0.324, 0.66, 0.846 ], [ 0.132, 0.235, 0.303 ] ]
event_2 [ 0.6254740503495584, 1.617369458077312, 12.767438226146623 ] [ [ 0.054, 0.099, 0.144 ], [ 0.297, 0.546, 0.689 ] ]
```

`bm.fitRecurrent` fits recurrent events (Sparapani et al. 2020). Each subject has a list of event times and an end of follow-up; its records run to the
end of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the
intensity can depend on the history. `predict` gives the intensity at every record and its running sum, the expected number of events up to that time
given the history. R's data (`set.seed(3)`) have a subject per row and the event times in a file of their own:

```js
const subjects = readCsv(`${DATA}/recurrent.csv`);
const recurrentEvents = readCsv(`${DATA}/recurrent_events.csv`);
const eventTimes = subjects.x.map(() => []);
recurrentEvents.subject.forEach((s, i) => eventTimes[s - 1].push(recurrentEvents.time[i]));
const recurrent = await bm.fitRecurrent({ x: subjects.x }, eventTimes, subjects.end_time, { seed: 1, numChains: 4 });
const expected = await recurrent.predict({ x: subjects.x }, eventTimes, subjects.end_time);
const recurrentRows = [0, 1, 2].map((i) => [subjects.x[i], subjects.end_time[i], eventTimes[i].length, expected.expected_mean[i], expected.expected_sd[i],
  expected.expected_lower[i], expected.expected_upper[i]]);
check(3109, { table: recurrentRows.flat() });
console.log(recurrentRows.map((r) => round(r, 3)));
```

```
[
  [
    0.168,    23,
        1, 0.883,
    0.165, 0.545,
    1.198
  ],
  [
    0.808,    29,
        2, 3.689,
    0.297, 3.131,
    4.301
  ],
  [
    0.385,    42,
        1, 2.184,
    0.335, 1.459,
    2.857
  ]
]
```

## Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. `bm.fitHurdle` fits two models, as in the two-part models of Linero et al. (2020): probit BART of whether
y > 0, with probability p(x), and BART regression of log y on the rows with y > 0, with mean mu(x) and error variance sigma^2. Each pair of posterior
draws gives a draw of the mean response p(x) exp(mu(x) + sigma^2 / 2) and one from the posterior predictive distribution, which is zero with
probability 1 - p(x) and log-normal otherwise. The data are R's (`set.seed(4)`):

```js
const hurdleData = readCsv(`${DATA}/hurdle.csv`);
const hurdle = await bm.fitHurdle({ x1: hurdleData.x1, x2: hurdleData.x2 }, hurdleData.y, { seed: 1, numChains: 4 });
const h = await hurdle.predict({ x1: [0.1, 0.9], x2: [0.5, 0.5] });
const hurdleRows = [0, 1].map((i) => ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map((k) => h[k][i]));
check(3143, { summary: hurdleRows.flat() });
console.table(hurdleRows.map((r) => Object.fromEntries(["y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map((k, j) => [k, round(r[j], 3)]))));
console.log(`y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, which have a zero with probability ${h.prob_zero[0].toFixed(3)} and ${h.prob_zero[1].toFixed(3)}.`);
```

```
┌─────────┬───────┬──────────┬──────────┬──────────┬──────────┬───────────┬───────────────┐
│ (index) │ y_hat │ ci_lower │ ci_upper │ pi_lower │ pi_upper │ prob_zero │ positive_mean │
├─────────┼───────┼──────────┼──────────┼──────────┼──────────┼───────────┼───────────────┤
│ 0       │ 1.407 │ 0.632    │ 2.599    │ 0        │ 9.076    │ 0.741     │ 5.417         │
│ 1       │ 3.351 │ 2.293    │ 4.765    │ 0        │ 9.533    │ 0.183     │ 4.102         │
└─────────┴───────┴──────────┴──────────┴──────────┴──────────┴───────────┴───────────────┘
y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, which have a zero with probability 0.741 and 0.183.
```

## Prior weights, constraints and missing values

The options `covPriorVec`, `interactionConstraints`, `useMissingData` and `missingIndicators` of `bm.fit` work in all five models and apply to every
model each fits: the response and the propensity model of causal effects, the model of every type of event, both parts of the hurdle model. The models
add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector with a weight
per column of the covariates gives the added columns weight 1; `addedWeights` sets theirs too. An added column that no group of
`interactionConstraints` names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the covariates
and the hazard with time. A group may also name an added column (by its name, or by its number after the covariates), which then belongs to the groups
that name it only. With `useMissingData: true` the covariates may have missing values, which the trees handle as in `bm.fit` (Kapelner and Bleich
2015) in the propensity model and the person-time records too. Here a quarter of `x2` is missing (empty fields of R's data, `set.seed(5)`), and the
treatment, in a group of its own, cannot interact with the covariates, so the response is additive in it and every unit has the same effect:

```js
const optionsData = readCsv(`${DATA}/wrapper_options.csv`);
causal = await bm.fitCausal({ x1: optionsData.x1, x2: optionsData.x2 }, optionsData.z, optionsData.y,
  { seed: 1, numChains: 4, useMissingData: true, interactionConstraints: [["x1", "x2", "propensity_score"], ["treatment"]] });
causalEstimates = estimateRows(causal.estimates());
check(3186, { estimates: causalEstimates.flat() });
console.log(causalEstimates);
const cateMean = Array.from(causal.fitResults().cate_mean);
check(3204, { range: [Math.min(...cateMean), Math.max(...cateMean)] });
console.log(Math.min(...cateMean), Math.max(...cateMean));
```

```
[
  [
    1.4636285488931067,
    0.10837965245677263,
    1.2452759395555302,
    1.6847559830056973,
    500
  ],
  [
    1.4636285488931073,
    0.10837965245677253,
    1.245275939555521,
    1.6847559830056842,
    247
  ],
  [
    1.4636285488931073,
    0.1083796524567726,
    1.2452759395555215,
    1.684755983005684,
    253
  ]
]
1.463628548893107 1.4636285488931078
```

## Interoperability with other languages

Every language of bartMachine reads and writes the model file of `bart_machine_save`, and a loaded model predicts bit for bit as the saved one. R's
example saves the model of "Model persistence" and writes its first four rows with `write.csv` (which keeps 15 significant digits) for another
language to predict; here the file saved above is loaded and predicts those rows, read back from such a CSV file:

```js
const friedmanX = without(readCsv(`${DATA}/friedman_interactions_train.csv`), "y");
const csvPath = join(mkdtempSync(join(tmpdir(), "bart-")), "x_new.csv");
// R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE): 15 significant digits
const columnNames = Object.keys(friedmanX);
writeFileSync(csvPath, [columnNames.join(","), ...range(0, 4).map((i) => columnNames.map((n) => Number(friedmanX[n][i].toPrecision(15))).join(","))].join("\n") + "\n");
const demo = await bm.load(path); // the file of bart_machine_save, from R or any other language
const yNew = await demo.predict(readCsv(csvPath));
check(3373, { y_hat: yNew });
console.log(round(yNew, 6));
```

```
[ 11.786411, 22.810381, 17.655042, 4.929971 ]
```

# Discussion

`bartmachine` gives JavaScript the engine of the R package: the same models, bit for bit, for the same data, options and seed, and model files that
every language reads, in Node and in browsers. What R's package does in R itself (the summaries of a model, the searches of `bartMachineCV`,
`k_fold_cv`'s error statistics, the linearity test) takes a few lines of JavaScript on the out-of-fold predictions and permutation tests that the engine
computes, as shown above. Not in the JavaScript package: R's convergence diagnostics beyond sigma^2 (or the number of leaves), the cross-validated choice
among the variable selection rules, the posterior split probabilities of the sparse prior, the hyperparameter
searches other than a grid, a Shapiro-Wilk test with more than three decimals, and the additions to the sampler of version 2.3.0 (a linear part and
random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian causal forests), which join once the bindings wrap them. R's vignette also compares bartMachine with other BART packages in a calibration study (see R's
vignette).

The numbers of this document, compared with those of R's by `scripts/check_vignette.py`:

```js
if (process.env.BARTMACHINE_VIGNETTE_NUMBERS) writeFileSync(process.env.BARTMACHINE_VIGNETTE_NUMBERS, JSON.stringify(NUMBERS));
```

# Appendix

The appendix of R's vignette, "Sampling to Modify Tree Structure" (the grow, prune and change proposals and their Metropolis-Hastings ratios), is the
second part of [vignette_theory.md](vignette_theory.md).
