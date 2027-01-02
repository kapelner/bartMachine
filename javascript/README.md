# bartmachine for JavaScript

Bayesian additive regression trees (BART) for regression and classification, in Node and in the browser, with credible and prediction intervals,
missing values, variable selection, cross-validation and partial dependence. The package is the C++ engine of the R package
[bartMachine](https://github.com/kapelner/bartMachine): a compiled addon in Node and WebAssembly in the browser, with one API. The same data,
options and seed give the same model, bit for bit, as in R, Python, Ruby, MATLAB and the other languages, and a model saved in one is read by all.

This README is the guide of the package. It is made from `README.src.md` (edit that file, not this one) by `node scripts/build_readme.mjs`, which runs every JavaScript block in
order and puts what it printed below it, so the outputs are real. The API pages are made by TypeDoc from `lib/index.d.ts` (`npm run docs`, into
`docs/api`), and `examples/browser` is a page that fits a model in a Web Worker. [docs/vignette.md](docs/vignette.md) is the counterpart of the
vignette of the R package: its sections, data and seeds in JavaScript, with the same numbers as R's.

## What BART is

BART (Chipman, George and McCulloch 2010) models a response as a sum of many small regression trees plus noise: y = T_1(x) + ... + T_m(x) + e,
with e normal with variance sigma^2. A prior keeps every tree small, so each explains a little, and a Markov chain Monte Carlo sampler draws trees
and sigma^2 from their posterior distribution. The result is not one fitted function but many draws of it. Their average is the prediction, and
their spread says how sure the model is: credible intervals for the regression function and prediction intervals for new observations come with the
fit. For a response with two classes the same trees model the probit of the probability of one class.

## Installing

```
npm install bartmachine        # once the package is on npm
```

Node 20 or later. The package is an ES module (`import`; from CommonJS, `await import("bartmachine")`, or `require` in Node 22.12 and later).
In Node the addon is loaded from `prebuilds/` if there is one for the platform, and is otherwise compiled on installation, which needs a C++17
compiler and Python (for node-gyp). In a browser, or with any bundler that honours the `exports` of package.json, `import "bartmachine"` gives the
WebAssembly build; `import "bartmachine/browser"` asks for it by name.

On Linux the addon uses OpenMP for its threads, prebuilt or compiled, so GCC's OpenMP library, `libgomp.so.1`, must be on the machine. Most systems
have it, but slim images such as `node:22-slim` do not: there `npm install` finds that the prebuilt addon does not load and tries to compile it, and
with install scripts off the import fails with "libgomp.so.1: cannot open shared object file". Install it first: `apt-get install libgomp1` (Debian,
Ubuntu) or `dnf install libgomp` (Fedora, RHEL). The WebAssembly build does not need it.

```js
import * as bart from "bartmachine";

console.log(bart.engineVersion());
```

```
2.4.0
```

## Data

Data are rows of numbers (the columns are then called x1, x2, ...), an object of columns by name, or an array of records such as
`[{ age: 31, group: "a" }, ...]`. A column of strings is a factor. `null`, `undefined` and `NaN` are missing values. Results are `Float64Array`s
and `Matrix` objects (`get(i, j)`, `row(i)`, `column(j)`, `toArrays()`).

The data of this guide are Friedman's (1991): five predictors matter, in a way that no linear model finds, and five do not.

```js
let state = 1; // a small random generator, so that the guide is the same in every run
const uniform = () => (state = (Math.imul(state, 1103515245) + 12345) >>> 0) / 2 ** 32;
const normal = () => Math.sqrt(-2 * Math.log(1 - uniform())) * Math.cos(2 * Math.PI * uniform());
const n = 300;
const x = Array.from({ length: n }, () => Array.from({ length: 10 }, uniform));
const f = x.map((r) => 10 * Math.sin(Math.PI * r[0] * r[1]) + 20 * (r[2] - 0.5) ** 2 + 10 * r[3] + 5 * r[4]);
const y = f.map((v) => v + normal());
const [xTrain, yTrain, xTest, yTest, fTest] = [x.slice(0, 200), y.slice(0, 200), x.slice(200), y.slice(200), f.slice(200)];
console.log(xTrain.length, "rows to fit,", xTest.length, "to test");
```

```
200 rows to fit, 100 to test
```

## A regression

Every call that can take long returns a promise. In Node the work runs on a thread of Node's pool, so the event loop stays free.

```js
const model = await bart.bartMachine(xTrain, yTrain, { seed: 1, numChains: 4, numThreads: 2 });
console.log(model.numTrees, "trees,", model.numSamples, "draws, features", model.features.join(" "));
console.log(model.summary()); // R's print(model): its summary, from the engine
```

```
50 trees, 1000 draws, features x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
bartMachine v2.4.0 for regression

training data size: n = 200 and p = 10 
built in 0 secs on 2 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 6.659 
avg sigsq estimate after burn-in: 0.90149 
split R-hat for f(x), largest of 50 training rows: 1.410 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
sampling error of the mean prediction: 0.0012 of the variance of y (4 chains) 

in-sample statistics:
 L1 = 87.85 
 L2 = 63.51 
 rmse = 0.56 
 Pseudo-Rsq = 0.9873
p-val for shapiro-wilk test of normality of residuals: 0.62819 
p-val for zero-mean noise: 0.99282 

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


```

`seed` and `numChains` together make the model reproducible: the same on every machine and for any number of threads. Without `numChains` there
is one chain per thread, so the model would depend on the machine. These are the options and their defaults, which are the engine's; the
[declarations](lib/index.d.ts) explain each.

```js
console.log(bart.defaultOptions());
```

```
{
  numTrees: 50,
  numBurnIn: 250,
  numSamples: 0,
  alpha: 0.95,
  beta: 2,
  k: 2,
  q: 0.9,
  nu: 3,
  numChains: 0,
  thin: 1,
  numCuts: 0,
  dispersedStarts: false,
  changeAnyNode: false,
  sampleK: -1,
  sparse: -1,
  numWarmStart: 0,
  factorOrders: 0,
  useMissingData: false,
  missingIndicators: false,
  mhProbSteps: [ 2.5, 2.5, 4 ],
  keepLeafYAvg: false,
  sSqY: 'mse',
  responseTransform: 'none',
  nonparametricErrors: false,
  errorPrior: null,
  sigSqEst: null,
  seed: null,
  covPriorVec: null,
  interactionConstraints: null,
  quantile: null
}
```

`predict` gives the posterior mean. New data have the columns of the training data by name, in any order, or, as rows of numbers, in the same order.

```js
const yHat = await model.predict(xTest);
const rmse = (yHat, y) => bart.regressionErrors(y, yHat).rmse; // the engine's errors, as R's: also L1_err, L2_err and PseudoRsq
console.log("RMSE on the held-out rows:", rmse(yHat, yTest).toFixed(2), "(the noise has standard deviation 1)");
```

```
RMSE on the held-out rows: 1.37 (the noise has standard deviation 1)
```

### Intervals

A credible interval is for the regression function f(x), a prediction interval for a new response at x, which also has the noise. The prediction
intervals are the exact quantiles of the posterior predictive distribution.

```js
const credible = await model.calcCredibleIntervals(xTest, { confLevel: 0.95 });
const prediction = await model.calcPredictionIntervals(xTest, { confLevel: 0.95 });
const fixed = (values) => values.map((v) => v.toFixed(2)).join(", ");
for (let i = 0; i < 3; i++) console.log(`f = ${fTest[i].toFixed(2)} in [${fixed(credible.row(i))}]   y = ${yTest[i].toFixed(2)} in [${fixed(prediction.row(i))}]`);
const covered = (ends, values) => values.filter((v, i) => ends.get(i, 0) <= v && v <= ends.get(i, 1)).length / values.length;
console.log("credible intervals that hold f:", covered(credible, fTest), " prediction intervals that hold y:", covered(prediction, yTest));
```

```
f = 15.58 in [12.87, 17.55]   y = 14.72 in [12.13, 18.01]
f = 13.25 in [10.40, 15.66]   y = 13.60 in [10.15, 16.51]
f = 11.66 in [9.27, 14.57]   y = 10.72 in [8.78, 15.20]
credible intervals that hold f: 0.97  prediction intervals that hold y: 0.98
```

The draws themselves are there too, a row per observation, for any other summary:

```js
const draws = await model.bartMachineGetPosterior(xTest);
console.log(draws.rows, "x", draws.columns, " P(f > 15) at the first row:", draws.row(0).filter((v) => v > 15).length / draws.columns);
```

```
100 x 1000  P(f > 15) at the first row: 0.458
```

### Has the sampler converged?

`convergence()` gives the split R-hat of Vehtari et al. (2021) and the effective sample sizes of the draws of sigma^2. An R-hat close to 1 (below
1.01 is the usual rule, and no more than 1.05) says that the chains agree.

A larger value, as here, says that the chains still differ in their sigma^2 after the burn-in. This diagnostic flags many BART fits whose
predictions are good all the same, as this one's are, so do not choose the burn-in by it alone: compare the error on held-out data for a few
values of `numBurnIn`, or use `numWarmStart: 10`, which starts the chains from good trees.

```js
console.log(model.convergence());
```

```
{
  rhat: 1.2614107045884446,
  essBulk: 12.067091076246045,
  essTail: 26.193990053595694
}
```

`bartMachineConvergenceDiagnostics` gives what R's `bart_machine_convergence_diagnostics()` does: R-hat, bulk and tail ESS and Geweke z-scores of sigma^2, the number of
leaves and f(x) at rows of the training data (which a model does not keep, so they are given again; rows are numbered from 0, and from 1 in
the text, as R's). Its text is
R's `print()`, and `results` has every number by R's name.

```js
const diagnostics = await model.bartMachineConvergenceDiagnostics(xTrain, { numRows: 10 });
console.log(String(diagnostics));
console.log("largest R-hat:", diagnostics.results.max_rhat[0].toFixed(3));
```

```
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, all started from stumps
  sigsq        R-hat   1.261  ESS bulk      12  ESS tail      26  Geweke max|z|  3.89  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.217  ESS bulk      14  ESS tail      36  Geweke max|z|  4.62  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 10 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.160, max 1.338;  ESS bulk: min 10;  ESS tail: min 39
    10 of 10 rows with R-hat > 1.01: 23 (1.338), 134 (1.278), 200 (1.218), 156 (1.199), 1 (1.177), 112 (1.142), 67 (1.131), 45 (1.096), 89 (1.048), 178 (1.039)
    Geweke max|z|: median 3.68, max 7.52;  7 of 10 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 9 of 12 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.

largest R-hat: 1.338
```

### Plots

JavaScript has no graphics of its own, so the engine draws the plots of the R package itself. Every plot is a `Figure`: `pixels()` gives
`{ data: Uint8ClampedArray, width, height }`, which a canvas takes as it is (`new ImageData(data, width, height)`), `png()` a PNG file, `save()`
writes it (Node), and `description` says what is drawn, for a plotting library.

The trees themselves are drawn by the option `printTreeIllustrations: true` of the functions that fit (Node), to PNG files in the working directory, one per
posterior sample.

```js
const figures = {
  convergence: bart.plots.plotConvergenceDiagnostics(model),
  errors: model.checkAssumptionErrorNormality().figure,
  fit: await bart.plots.plotYVsYhat(model, xTest, yTest, { intervals: "prediction", inSample: false }),
  sigsqs: bart.plots.sigsqsHistogram(model),
};
for (const [name, figure] of Object.entries(figures)) savePng(figure, `${name}.png`, { width: 900, height: 600 });
const image = figures.fit.pixels({ width: 900, height: 600 });
console.log(image.data.constructor.name, image.width, "x", image.height, "; a PNG file of", figures.fit.png().length, "bytes");
```

```
Uint8ClampedArray 900 x 600 ; a PNG file of 1920813 bytes
```

(`savePng` is a helper of the script that builds this README: it compresses the pixels with Node's zlib, since the engine's own PNG files are not
compressed.)

![Fitted against actual values with prediction intervals](images/fit.png)

The convergence diagnostics are those of R's `plot_convergence_diagnostics`: sigma^2 by iteration (burn-in and chains are marked), the share of
the proposals that were accepted, and the sizes and depths of the trees.

![Convergence diagnostics](images/convergence.png)

The normal QQ plot of the residuals is the `figure` of `checkAssumptionErrorNormality()`; that of `checkAssumptionHomoskedasticity(xTrain)` shows them against the
fitted values:

![Normal QQ plot of the residuals](images/errors.png)

`checkAssumptionHomoskedasticity`, `checkAssumptionIndependence` and `checkAssumptionErrorNormality` test them, as R's `check_assumption_*()`: small p-values speak against constant variance,
independence (along an `order`, `groups` or `coordinates` of the rows) and normal noise.

```js
const check = await model.checkAssumptionHomoskedasticity(xTrain, { tests: ["breusch_pagan", "white"] });
for (const { test, statistic, p_value } of [...check.table, ...model.checkAssumptionErrorNormality().table]) console.log(test, statistic.toFixed(3), p_value.toFixed(3));
```

```
breusch_pagan 12.544 0.250
white 3.265 0.195
shapiro_wilk 0.994 0.628
t_test_mean_zero 0.009 0.993
```

`summaryValues()` has the numbers of R's `summary()`, whose text is `summary()`; `tidy()` and `glance()` are R's `tidy()` and `glance()`.

![Posterior of sigma^2](images/sigsqs.png)

### Checking a fitted model

R's checks of fitted models are methods of every kind of model, with R's numbers for the same seed. They predict each row by models of the other folds, or predict new data, and say in their
error which kinds of model they are for.

| Method | What it shows |
|---|---|
| `checkCalibration(x)` | whether predicted probabilities are the shares that occur, or the responses are where their predictive distributions have them |
| `logPredictiveDensity(x)` | the log density of held-out responses, to compare models |
| `checkPosteriorPredictive(x, { statistics })` | statistics of the responses, your own functions too, against those of responses that the model simulates |
| `checkSystematicErrorRegions(x)` | regions of the predictors where the predictions are too low or too high on average |
| `checkExtrapolation(x, newData)` | which new rows are unlike the training data |
| `checkSurvivalPredictions(x)` | discrimination, Brier score and calibration of a survival model |
| `checkCausalAssumptions(x)` | overlap, balance and sensitivity of a causal model |

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverageByPrediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

`x` is the training data, which a model does not keep; it can be null where `newData` are given with their response. The result has R's tables as arrays of records, R's text by `String()` (and
`console.log`), and R's plot as `figure`, or `figures` of the last two.

```js
console.log(await model.checkCalibration(xTrain, { seed: 1, numThreads: 2 }));
const spread = (values) => Math.max(...values) - Math.min(...values);
const predictive = await model.checkPosteriorPredictive(xTrain, { statistics: ["skewness", { spread }], seed: 1, numThreads: 2 });
for (const { statistic, observed, lower, upper } of predictive.table) console.log(statistic, observed.toFixed(2), "simulated:", lower.toFixed(2), "to", upper.toFixed(2));
```

```
      test  statistic df   p_value   n
1 location -0.7409567 NA 0.4587197 200
2   spread -1.4004238 NA 0.1613865 200
3 skewness -1.1498303 NA 0.2502138 200
4  omnibus  3.8323134  3 0.2801499 200
5 coverage  3.4312300  3 0.3297915 200

share of the responses in the 90% prediction interval, by the size of the prediction:
 from   to  n coverage lower upper
  2.5 11.1 50     0.94 0.838 0.979
 11.3 15.7 50     0.84 0.715 0.917
 15.7 18.9 50     0.92 0.812 0.968
 18.9 23.7 50     0.92 0.812 0.968

skewness -0.13 simulated: -0.26 to -0.04
spread 22.69 simulated: 20.32 to 25.21
```

## Classification

A response with two labels makes a classification. Strings and booleans are labels; numbers are with `classification: true`. `predict` gives the
probability of the second label in sorted order unless `positiveClass` names the other.

```js
const median = [...y].sort((a, b) => a - b)[n / 2];
const labels = y.map((v) => (v > median ? "high" : "low"));
const classifier = await bart.bartMachine(xTrain, labels.slice(0, 200), { positiveClass: "high", seed: 1, numChains: 4, numThreads: 2 });
console.log(classifier.classes, Array.from((await classifier.predict(xTest)).subarray(0, 4), (p) => p.toFixed(3)));
const classErrors = bart.classificationErrors(labels.slice(200).map((v) => v === "high"), await classifier.predict(xTest)); // "high": the class of the probabilities
console.log("accuracy:", (1 - classErrors.misclassification_error).toFixed(3), "Brier score:", classErrors.brier_score.toFixed(4),
  "log loss:", classErrors.log_loss.toFixed(4));
```

```
[ 'low', 'high' ] [ '0.192', '0.597', '0.365', '0.742' ]
accuracy: 0.830 Brier score: 0.1119 log loss: 0.3475
```

## Missing values and factors

A column of strings is a factor: the trees split on an indicator per level. Missing values are an error unless `useMissingData: true`. With it,
every split also learns to which side the missing values go, so no imputation is needed (Kapelner and Bleich 2015), and with
`missingIndicators: true` the trees can also split on whether a value is missing.

```js
const records = x.map((r) => ({ x1: r[0], x2: r[1], x3: r[2], x4: uniform() < 0.15 ? null : r[3], x5: r[4], group: uniform() < 0.05 ? null : "abc"[Math.floor(3 * uniform())] }));
const yGroups = y.map((v, i) => v + (records[i].group === "c" ? 3 : 0));
const withMissing = await bart.bartMachine(records.slice(0, 200), yGroups.slice(0, 200), { useMissingData: true, missingIndicators: true, seed: 1, numChains: 4, numThreads: 2 });
console.log(withMissing.features.join(" "));
console.log(withMissing.columns.map((c) => `${c.name}${c.levels ? ": " + c.levels.join("/") : ""}`).join(", "));
```

```
x1 x2 x3 x4 x5 group_a group_b group_c M_x4 M_group_a M_group_b M_group_c
x1, x2, x3, x4, x5, group: a/b/c
```

New data may have missing values anywhere, and levels that the model has not seen. Such a level is none of the model's levels, which is not the
same as a missing value.

```js
const newRows = [{ x1: 0.5, x2: 0.5, x3: 0.5, x4: null, x5: 0.5, group: "c" }, { x1: 0.5, x2: 0.5, x3: 0.5, x4: 0.5, x5: null, group: "new level" }];
console.log(Array.from(await withMissing.predict(newRows), (v) => v.toFixed(2)));
```

```
[ '17.60', '15.21' ]
```

## Which predictors matter

The inclusion proportion of a feature is its share of all splits. It is a description, not a test.

```js
console.log(Object.entries(model.getVarPropsOverChain()).map(([name, share]) => `${name} ${share.toFixed(3)}`).join("  "));
```

```
x1 0.299  x2 0.277  x3 0.142  x4 0.136  x5 0.104  x6 0.005  x7 0.002  x8 0.003  x9 0.005  x10 0.028
```

`investigateVarImportance` averages the shares over several models with few trees, where the features have to compete for the splits, and gives their spread.

```js
const small = { numBurnIn: 100, numSamples: 200, numChains: 2, seed: 1, numThreads: 2 };
const importance = await bart.investigateVarImportance(xTrain, yTrain, { ...small, numReplicates: 5, numTrees: 20 });
console.log(Object.entries(importance.mean).sort((a, b) => b[1] - a[1]).slice(0, 5).map(([name, share]) => `${name} ${share.toFixed(3)} (sd ${importance.sd[name].toFixed(3)})`).join("\n"));
savePng(importance.figure(), "importance.png", { width: 900, height: 500 });
```

```
x2 0.265 (sd 0.044)
x1 0.206 (sd 0.036)
x4 0.194 (sd 0.026)
x3 0.156 (sd 0.020)
x5 0.133 (sd 0.032)
```

![Inclusion proportions](images/importance.png)

A permutation test asks whether columns matter given the others: their rows are permuted together, the model is built again, and the fit of the
real model is compared with the fits of the permuted ones (`covImportanceTest`).

```js
for (const covariates of ["x4", ["x6", "x7", "x8", "x9", "x10"]]) {
  const test = await bart.covImportanceTest(xTrain, yTrain, { ...small, numTrees: 20, covariates, numPermutations: 39 });
  console.log(String(covariates).padEnd(18), "pseudo R^2", test.fit.toFixed(3), " p-value", test.pValue);
}
```

```
x4                 pseudo R^2 0.954  p-value 0.025
x6,x7,x8,x9,x10    pseudo R^2 0.954  p-value 0.625
```

With `stopAlpha` (R's `stop_alpha`) a test stops as soon as its p-value cannot fall below that level, which saves the fits of a column that
does not matter. `linearityTest` (R's `linearity_test`) asks whether y depends on x beyond a linear model: it tests BART on the residuals of
the least-squares fit (`olsResiduals`, on the model matrix that `dummifyData` gives), against models of those residuals with random
signs (sign flips, not permutations, so heteroskedastic noise does not look like non-linearity).

```js
const early = await bart.covImportanceTest(xTrain, yTrain, { ...small, numTrees: 20, covariates: "x8", numPermutations: 39, stopAlpha: 0.05 });
console.log("x8: p-value", early.pValue, "after", early.permutedFits.length, "of 39 permutations");
const linear = await bart.linearityTest(xTrain, yTrain, { ...small, numTrees: 20, numPermutations: 19, stopAlpha: 0.05 });
console.log("beyond a linear model: p-value", linear.pValue);
```

```
x8: p-value 0.75 after 3 of 39 permutations
beyond a linear model: p-value 0.05
```

Variable selection (Bleich et al. 2014) compares each feature's share of the splits with its shares when the response is permuted, by three rules
of increasing strictness: local, global SE and global max. The options of the models are given together as `model`, because `numTrees` and `alpha`
belong to the selection here.

```js
const chosen = await bart.varSelectionByPermute(xTrain, yTrain, { numReplicates: 5, numPermutations: 40, numTrees: 20, alpha: 0.05, numThreads: 2, model: { numBurnIn: 100, numSamples: 200, numChains: 2, seed: 1 } });
console.log("local:     ", chosen.local.join(" "), "\nglobal SE: ", chosen.globalSe.join(" "), "\nglobal max:", chosen.globalMax.join(" "));
savePng(chosen.figure(), "selection.png", { width: 900, height: 700 });
```

```
local:      x2 x1 x3 x4 
global SE:  x2 x1 
global max: x2 x1
```

![Variable selection](images/selection.png)

`interactionInvestigator` counts how often two features are split on in the same tree, one below the other. In Friedman's
function only x1 and x2 interact.

```js
const pairs = await bart.interactionInvestigator(xTrain, yTrain, { ...small, numReplicates: 5, numTrees: 20 });
let most = [0, 0];
pairs.features.forEach((_, i) => pairs.features.forEach((_, j) => { if (j >= i && pairs.mean.get(i, j) > pairs.mean.get(...most)) most = [i, j]; }));
console.log("the pair that interacts most:", most.map((i) => pairs.features[i]).join(" and "));
savePng(pairs.figure({ numVarPlot: 8 }), "interactions.png", { width: 900, height: 500 });
```

```
the pair that interacts most: x1 and x2
```

![Interactions](images/interactions.png)

## Partial dependence

The partial dependence of the prediction on a feature is its average over the data if the feature had a given value in every row. With the draws
it has a credible interval. `pdPlot` gives the averages and the plot (`plot: false`: no plot); R evaluates them at these quantiles of the feature:

```js
const sorted = xTrain.map((r) => r[2]).sort((a, b) => a - b);
const values = bart.plots.PD_QUANTILES.map((q) => sorted[Math.round(q * (sorted.length - 1))]);
const { averages: pd, figure } = await model.pdPlot(xTrain, "x3", values);
console.log(pd.rows, "values x", pd.columns, "draws");
console.log(values.map((v, i) => `${v.toFixed(2)}: ${(pd.row(i).reduce((a, b) => a + b) / pd.columns).toFixed(1)}`).join("  "));
savePng(figure, "pd.png", { width: 900, height: 500 });
```

```
11 values x 1000 draws
0.06: 16.8  0.12: 16.7  0.21: 14.9  0.31: 14.4  0.37: 13.3  0.50: 13.5  0.58: 13.8  0.69: 14.6  0.80: 15.0  0.92: 16.2  0.96: 17.8
```

![Partial dependence on x3](images/pd.png)

## Cross-validation

`kFoldCv` gives out-of-fold predictions for every combination of hyperparameters of a grid (`k`, `q`, `nu`, `alpha` and `numTrees`); any
loss can then compare them.

```js
const cv = await bart.kFoldCv(xTrain, yTrain, { k: [1, 2, 3, 5], numTrees: [20, 50] }, { ...small, kFolds: 5 });
const errors = cv.points.map((point, g) => [point, rmse(cv.predictions.column(g), yTrain)]).sort((a, b) => a[1] - b[1]);
for (const [point, error] of errors.slice(0, 4)) console.log(JSON.stringify(point).padEnd(24), "RMSE", error.toFixed(3));
```

```
{"k":3,"numTrees":50}    RMSE 1.711
{"k":2,"numTrees":50}    RMSE 1.748
{"k":2,"numTrees":20}    RMSE 1.843
{"k":5,"numTrees":50}    RMSE 1.876
```

`kFoldCv` does what R's `k_fold_cv()` does at every point: beside the predictions it gives the `folds`, the `errors` under R's names, the `oosError` by the
chosen `lossFunction`, the `best` point (from 0) and, for classes, the confusion matrices. `bartMachineCV` is R's `bartMachineCV()`: it tries settings (`kCvs`, `numTreesCvs`,
`nuQCvs`, `alphaCvs`, `numCutsCvs`, `sampleKCvs`, `sparseCvs`, `heteroskedasticCvs`) and builds the model of all rows with the best one. `const { model, cvStats } = await bart.bartMachineCV(x, y, { kCvs: [2, 3, 5],
numTreesCvs: [50, 200], seed: 1 })` gives that model and the settings tried, best first; with `search: "random"`, `"halving"` or `"bayesopt"` it searches
between the values with a `searchBudget`, and `cvTrials` has the trials. `varSelectionByPermuteCv` finds the rule of variable selection that predicts best.

For a regression, `lossFunction: "log_density"` compares models by the mean log predictive density of the held-out responses, on the scale of y, which judges the whole predictive
distribution and not only the mean as the RMSE does; `oosError` is its negative. `heteroskedastic: true` cross-validates models whose noise varies with the predictors, and
`heteroskedasticCvs: [false, true]` of `bartMachineCV` compares both kinds, by that loss unless another is given. The model is an `ExtendedModel` if a heteroskedastic one is chosen.

`rmseByNumTrees` compares numbers of trees on rows that are held out at random (R: `rmse_by_num_trees`):

```js
const byTrees = await bart.rmseByNumTrees(xTrain, yTrain, [5, 10, 20, 50, 100], { ...small, numReplicates: 3 });
console.log(byTrees.treeCounts.map((m, j) => `${m} trees: ${(byTrees.rmses.column(j).reduce((a, b) => a + b) / 3).toFixed(2)}`).join("  "));
savePng(byTrees.figure(), "rmse.png", { width: 900, height: 500 });
```

```
5 trees: 2.32  10 trees: 2.41  20 trees: 2.16  50 trees: 1.68  100 trees: 1.77
```

![RMSE by number of trees](images/rmse.png)

## Saving models, and sharing them with other languages

`toBytes()` gives a model in the engine's own format, which the packages for all languages read: a model built in JavaScript predicts the same
numbers in Python, Ruby, MATLAB and the others, and one built in Node works in a browser. `bartMachineSave(path)` writes it to a file (Node), and `bartMachineLoad` reads
a file or, in a browser, a URL. The bytes hold the trees, what is needed to predict and the labels of the classes, as
texts, but not the training data.

```js
import { tmpdir } from "node:os";
import { join } from "node:path";

const path = join(tmpdir(), "model.bart");
await model.bartMachineSave(path);
const loaded = await bart.bartMachineLoad(path);
console.log(model.toBytes().length, "bytes; same predictions:", (await loaded.predict(xTest)).every((v, i) => v === yHat[i]));
console.log(bart.fromBytes(classifier.toBytes()).classes);
loaded.free(); // gives the memory back now and not when the garbage collector gets to it
```

```
1360107 bytes; same predictions: true
[ 'low', 'high' ]
```

A loaded model predicts and gives intervals, split counts and the draws of sigma^2. It has no record of its sampler, so the convergence plots
need the model that was fitted.

`toBytes()` and `bartMachineSave` write version 2 of the format, with compact trees, or for a classification version 3, with the labels of its classes; `{ version: 1 }` writes the layout of bartMachine 2.2, for programs
that read only that. Both load:

```js
const v1 = model.toBytes({ version: 1 });
const fromV1 = bart.fromBytes(v1);
console.log(v1.length, "bytes in version 1,", model.toBytes().length, "in version 2; same predictions:",
  (await fromV1.predict(xTest)).every((v, i) => v === yHat[i]));
```

```
3856182 bytes in version 1, 1360107 in version 2; same predictions: true
```

## More than two classes

A response with three or more classes makes a `MulticlassModel`, as R's `bartMachine()` does with a factor of more than two levels (or call
`bartMachineMulticlass`). `multiclassMethod` is `"probit_independent"` (the default, as in R: a probit model per class, normalized), `"sequential"` (binary models one
after the other, in `classOrder`), `"probit"` (the multinomial probit, with a `referenceClass`) or `"logit"` (multinomial logistic regression, Murray 2021). The file holds the labels of the classes, so a
loaded model has them.

```js
const species = x.map((r) => (r[0] + r[1] < 0.8 ? "small" : r[0] + r[1] < 1.2 ? "medium" : "large"));
const multi = await bart.bartMachine(x.slice(0, 200), species.slice(0, 200), { numTrees: 20, seed: 1, numChains: 2, numThreads: 2 });
console.log(String(multi), multi.classes);
const p = await multi.predict(x.slice(200, 203));
console.log(p.toArrays().map((row) => row.map((v) => v.toFixed(2))), await multi.predictClass(x.slice(200, 203)));
const e = multi.errors(species.slice(200), await multi.predict(x.slice(200)));
console.log("misclassified out of sample:", e.misclassified[0].toFixed(3), "Brier score:", e.brier[0].toFixed(3));
console.log((await bart.fromBytes(multi.toBytes()).predictClass(x.slice(200, 203))).join(", "));
```

```
[object bartmachine.MulticlassModel: probit_independent, 3 classes, 20 trees, 1000 draws, 10 features] [ 'large', 'medium', 'small' ]
[
  [ '0.00', '0.03', '0.97' ],
  [ '0.18', '0.70', '0.13' ],
  [ '0.29', '0.49', '0.22' ]
] [ 'small', 'medium', 'medium' ]
misclassified out of sample: 0.070 Brier score: 0.193
small, medium, medium
```

`investigateVarImportance()`, `pdPlot()` and `covImportanceTest()` of such a model: the share of every feature in the splits of each forest, the
probability of every class along a feature (the plot has a panel per class), and the permutation test, of the Brier score.

```js
const share = multi.investigateVarImportance();
console.log(share.forests, multi.features.slice(0, 3).map((name) => share.mean[name].toFixed(3)));
console.log((await multi.pdPlot(x.slice(0, 200), 0, [0.2, 0.8])).averages.dims);   // values x draws x classes
const several = await bart.covImportanceTest(x.slice(0, 200), species.slice(0, 200), {
  covariates: 0, numPermutations: 9, numTrees: 20, seed: 1, numChains: 2, numThreads: 2,
});
console.log(several.fit.toFixed(3), several.pValue);
```

```
[ 'large', 'medium', 'small' ] [ '0.376', '0.383', '0.022' ]
[ 2, 1000, 3 ]
0.133 0.1
```

## Causal effects, survival, recurrent events, hurdle models and counts

Six models of bartMachine 2.3 are built on these fits, as in R: `bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`,
`bartMachineRecurrent`, `bartMachineHurdle` and `bartMachineCount`. Each takes the covariates as `bartMachine` does, its responses, every option of `bartMachine` (for each of its forests) and options
of its own. Results are objects under the engine's names, which are R's where R has them: a `Float64Array` for a vector, a `Matrix` for a matrix.
Saved models are files of version 3 of the format, which R's `bart_machine_load()` reads too, and `bartMachineLoad` and `fromBytes` return the right class for
a file of any kind.

```js
const w = { age: x.map((r) => 20 + 50 * r[5]), dose: x.map((r) => r[6]), site: x.map((r) => (r[7] < 0.5 ? "north" : "south")) };
const treated = w.dose.map((d) => (uniform() < 1 / (1 + Math.exp(-(d - 0.5) * 3)) ? 1 : 0));
const outcome = w.age.map((a, i) => a / 20 + treated[i] * (1 + w.dose[i]) + 0.5 * normal());
const fitSettings = { numTrees: 20, numBurnIn: 100, numSamples: 200, numChains: 2, seed: 1, numThreads: 2 };
const head = (k) => Object.fromEntries(Object.entries(w).map(([name, v]) => [name, v.slice(0, k)]));

const causal = await bart.bartMachineCausal(w, treated, outcome, fitSettings);
const est = causal.estimates();
est.estimand.forEach((name, i) => console.log(name, est.estimate[i].toFixed(3), `(${est.lower[i].toFixed(3)}, ${est.upper[i].toFixed(3)})`, "n =", est.n[i]));
console.log("individual effects:", Array.from((await causal.predict(head(3))).cate_mean, (v) => v.toFixed(2)));

const time = w.dose.map((d) => Math.round((-Math.log(1 - uniform()) / Math.exp(d)) * 1000) / 1000 + 0.01);
const event = time.map(() => (uniform() < 0.7 ? 1 : 0));
const survival = await bart.bartMachineSurvival(w, time, event, { numTimePoints: 10, ...fitSettings });
const curves = await survival.predict(head(3));
console.log("survival of row 1:", Array.from(curves.survival_mean.column(0), (v) => v.toFixed(3)).join(" "));
console.log("RMST:", Array.from(curves.rmst_mean, (v) => v.toFixed(3)), "median:", Array.from(curves.median_estimate, (v) => v.toFixed(3)));
const hr = await survival.bartMachineHazardRatio({ ...w, dose: w.dose.map(() => 0.9) }, { ...w, dose: w.dose.map(() => 0.1) });
console.log("hazard ratio of dose 0.9 to 0.1 over the grid:", hr.mean.at(-1).toFixed(3));

const amount = w.dose.map((d, i) => (uniform() < d ? Math.exp(w.age[i] / 50 + 0.3 * normal()) : 0));
const hurdle = await bart.bartMachineHurdle(w, amount, fitSettings);
const h = await hurdle.predict(head(3));
for (const k of ["mean", "lower", "upper", "prob_zero", "positive_mean"]) console.log(k.padEnd(14), Array.from(h[k], (v) => v.toFixed(3)).join(" "));
const again = bart.fromBytes(hurdle.toBytes());
console.log(again instanceof bart.HurdleModel, (await again.predict(head(3))).mean.every((v, i) => v === h.mean[i]));
```

```
ATE 1.587 (1.458, 1.715) n = 300
ATT 1.673 (1.540, 1.794) n = 149
ATC 1.503 (1.369, 1.639) n = 151
individual effects: [ '1.80', '1.83', '1.65' ]
survival of row 1: 0.914 0.823 0.735 0.635 0.530 0.433 0.341 0.258 0.169 0.057
RMST: [ '1.021', '0.997', '1.263' ] median: [ '0.517', '0.517', '0.655' ]
hazard ratio of dose 0.9 to 0.1 over the grid: 1.384
mean           2.534 2.971 0.592
lower          2.061 2.513 0.147
upper          2.999 3.597 1.089
prob_zero      0.074 0.082 0.765
positive_mean  2.735 3.241 2.521
true true
```

`bartMachineCompetingRisks` takes event codes 1, 2, ... (0: censored) and adds the cumulative incidence; `bartMachineRecurrent(x, eventTimes, endTime)` takes the
times of each subject's events and the end of its follow-up, and its `predict` new histories. `bartMachineCount(x, y, { family, exposure })` is Poisson or
`"negative_binomial"` regression of counts (log-linear BART, Murray 2021): `predict(xNew, { exposure: 10 })` gives the expected count (`mean`, `lower`, `upper`), the prediction
interval of a new count (`pi_lower`, `pi_upper`) and the probability that it is 0 (`prob_zero`). `summaryValues()` holds what the file stores besides the
trees (for the causal model the estimates, for survival the grid and the counts), `summary()` is the text that R prints, `fitResults()` what only fitting gives at the training rows. No
plots are offered for these models yet.

## Linear parts, groups, censored and ordinal responses, unequal noise

`bartMachineExtended` is R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, and `heteroskedastic`; the parts can be
combined. `bartMachineOrdinal` is `bartMachine()` with an ordered factor of three or more levels, which are given from the lowest to the highest. Both take the
options of `bartMachine` and make an `ExtendedModel`. Its `predict` gives the mean with its credible interval and, for a regression, the interval of a new response and
the standard deviation of the noise at each row (its draws: `bartMachineGetSdPosterior`); `trees()` is the model of its trees, for what is asked about trees; `bartMachineConvergenceDiagnostics(x)` checks
the chains as R does, f(x) with the linear part and the intercepts; `summary()` is R's text.

```js
const mixed = await bart.bartMachineExtended(w, outcome, { linearCovariates: "age", randomIntercepts: "site", ...fitSettings });
const slopes = mixed.getLinearPart().beta.column(0);
console.log(mixed.kind, "slope of age:", (slopes.reduce((a, b) => a + b) / slopes.length).toFixed(3), "groups:", mixed.groups);
const at = await mixed.predict(head(3));
for (const k of ["mean", "prediction_lower", "prediction_upper", "sd_mean"]) console.log(k.padEnd(17), Array.from(at[k], (v) => v.toFixed(3)).join(" "));

const aft = await bart.bartMachineExtended(w, time.map(Math.log), { censored: event.map((e) => e === 0), ...fitSettings });
console.log("survival of row 1 at 0.2, 0.5, 1:", Array.from((await aft.bartMachineAftSurvival(head(3), [0.2, 0.5, 1])).survival_mean.column(0), (v) => v.toFixed(3)).join(" "));

const grade = outcome.map((v) => (v < 2 ? "low" : v < 3 ? "middle" : "high"));
const ordinal = await bart.bartMachineOrdinal(w, grade, ["low", "middle", "high"], fitSettings);
console.log((await ordinal.predict(head(3))).class_probs.toArrays().map((row) => row.map((v) => v.toFixed(2))), await ordinal.predictClass(head(3)));
```

```
random_intercepts slope of age: 0.050 groups: [ 'north', 'south' ]
mean              3.614 4.037 2.827
prediction_lower  1.795 2.195 0.984
prediction_upper  5.432 5.873 4.687
sd_mean           0.908 0.908 0.908
survival of row 1 at 0.2, 0.5, 1: 0.736 0.431 0.217
[
  [ '0.06', '0.23', '0.70' ],
  [ '0.03', '0.17', '0.80' ],
  [ '0.21', '0.37', '0.42' ]
] [ 'high', 'high', 'high' ]
```

`yUpper` instead of `censored` gives the upper ends of responses that are known to lie in an interval; `ordinalLink: "cloglog"` is the other link of `bartMachineOrdinal`, and
`getCutpoints()` its cutpoints. A file does not hold the order of all columns of the training data, so a loaded model with a linear part or random
intercepts takes new data with names only.

What R does with many ordinal models needs the option `levels`, the labels from the lowest to the highest: `kFoldCv`, `bartMachineCV`, `covImportanceTest`,
`investigateVarImportance`, `interactionInvestigator`, and (in `model`, the options of the models) `varSelectionByPermute` and `varSelectionByPermuteCv` take it, with
`ordinalLink`, `linearCovariates` and `randomIntercepts`. They compare models by the ranked probability score (`lossFunction: "rps"`), which is aware of the order of
the levels. `pdPlot(x, j, values)` of an ordinal model gives the partial dependence of every level's probability (`averages`: values x draws x levels) and of the latent mean (`latent`).

## A quantile instead of the mean

`quantile: 0.9` of `bartMachine`, `bartMachineExtended` or `kFoldCv` (R's option) models the 0.9 quantile of y instead of its mean (quantile BART), alone or with linear covariates and
random intercepts; `k` is then 5 unless it is given. There are credible but no prediction intervals: for an interval of a new y, fit a model for each end. The errors are the check loss.

## Errors that are not normal

`nonparametricErrors: true` of `bartMachine` or `bartMachineExtended` (R's option) models the errors of a regression by a Dirichlet-process mixture of normals, estimated with the
trees: they may be skewed, have several modes or heavy tails, but their distribution is the same at every x. The model is an `ExtendedModel` whose predictions are E(y | x) and
whose prediction intervals are quantiles of the mixture. `await model.getErrorDensity()` gives the estimated density of the errors (`grid`, `density`, `intervals`) and the number
of clusters in every draw. It goes with `linearCovariates`, but with none of the other parts; `errorPrior` sets the parts of the prior, such as `{ nu: 3, q: 0.9 }`.

## Bayesian causal forests

`bartMachineBcf` is R's `bart_machine_bcf()` (Hahn, Murray and Carvalho 2020): one forest for the response without treatment and another, with a stronger prior, for the
effect. The options of `bartMachine` are those of the first, with R's defaults for this model (200 trees, 500 iterations of burn-in, 1000 samples). The propensity
scores are estimated unless `propensity` gives them; new rows then need theirs too. Missing values of the covariates, also of new rows, are imputed from the other covariates by models
of their own (`impute: false`: they are an error); the file of a model does not hold these, so a loaded model needs rows without missing values.

```js
const forest = await bart.bartMachineBcf(w, treated, outcome, { numEffectTrees: 10, ...fitSettings });
const average = forest.estimates();
average.estimand.forEach((name, i) => console.log(name, average.estimate[i].toFixed(3), `(${average.lower[i].toFixed(3)}, ${average.upper[i].toFixed(3)})`));
console.log("individual effects:", Array.from((await forest.bcfEffects(head(3))).cate_mean, (v) => v.toFixed(2)));
console.log(bart.fromBytes(forest.toBytes()) instanceof bart.BcfModel);
```

```
ATE 1.598 (1.463, 1.720)
ATT 1.682 (1.546, 1.812)
ATC 1.515 (1.323, 1.645)
individual effects: [ '1.81', '1.82', '1.66' ]
true
```

## Stopping, progress and threads

In Node the chains run in parallel, one per thread, and so do predictions and the functions that build many models; `numThreads` is the number of
processors by default. An `AbortSignal` stops any call, which then rejects with the signal's reason. `onProgress` gets the share of the work that
is done, and stops it by returning `false`.

```js
const started = performance.now();
let reports = 0;
await bart.bartMachine(xTrain, yTrain, { seed: 1, numChains: 4, numThreads: 2, onProgress: () => void reports++ });
console.log(`${((performance.now() - started) / 1000).toFixed(2)} s for 200 rows, 10 columns, 50 trees, 4 chains of 250 + 250 iterations on 2 threads; ${reports} reports`);

try {
  await bart.bartMachine(xTrain, yTrain, { numSamples: 10_000_000, signal: AbortSignal.timeout(200) });
} catch (e) {
  console.log("stopped:", e.name);
}
try {
  await bart.bartMachine(xTrain, yTrain, { numSamples: 10_000_000, onProgress: (share) => share < 0.0001 });
} catch (e) {
  console.log("stopped:", e.name, e.code);
}
```

```
0.05 s for 200 rows, 10 columns, 50 trees, 4 chains of 250 + 250 iterations on 2 threads; 1 reports
stopped: TimeoutError
stopped: BartError INTERRUPTED
```

More chains than threads take longer, since every chain repeats the burn-in; fewer leave processors idle.

### Building in the background

With `wait: false`, R's `wait = FALSE`, `bartMachine` and the other functions that build a model, `bartMachineCV` among them, give a `BartMachineBuild` as soon as the data are prepared, and
the model is built in the background, on threads of the engine. Unlike `onProgress` returning `false`, which gives a fit up, `bartMachineStop` keeps the draws that there are:

```js
const build = await bart.bartMachine(xTrain, yTrain, { numSamples: 1_000_000, numChains: 2, seed: 1, wait: false });
while (build.bartMachineProgress({ convergence: false }).numSamplesCompleted < 1000) await new Promise((resolve) => setTimeout(resolve, 10));
const shortened = await build.bartMachineStop().bartMachineWait();
console.log(shortened.numSamples >= 1000, build.bartMachineProgress().stopped);
```

```
true true
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its `numSamples` and chains gives. Stopped in the burn-in there is none,
and `bartMachineWait` rejects. The forests of several classes, types of event or parts of a hurdle model stop with the same draws. A causal model needs its propensity scores and
`bartMachineCV` its choice of the setting: stopped before, there is no model; stopped later, only the outcome model or the last model has fewer draws. `bartMachineWait` resolves to what
`wait: true` gives, without holding a thread meanwhile; its `signal` ends the waiting, not the build. In Node only: see below.

`bartMachineProgress` also has the `convergence` of the chains and the `samplingError` of the mean prediction so far, for models with one forest or with the parts of `bartMachineExtended` and
`bartMachineOrdinal`. With many draws they can take a second or two, for which JavaScript waits: `convergence: false` leaves them out.

`bartMachineWatch`, R's `bart_machine_watch()`, plots the draws of these models while they are made: sigma^2, or the number of leaves, of every chain by iteration. Its `onPlot` gets the plot every
`timeDelayInSeconds` until the build has ended, as in `await build.bartMachineWatch({ timeDelayInSeconds: 1, onPlot: (now) => now.figure.save("build.png") })`; it could also send the picture to a
web page. JavaScript is free meanwhile. `timeDelayInSeconds: null` plots once, and the promise gives the last progress with its `figure` and `draws`.

### In the browser

The WebAssembly build has the same functions and gives the same numbers, with these differences:

- It has one thread (threads of WebAssembly need a page that is served with cross-origin isolation headers), so `numThreads` has no effect; with a
  seed, `numChains` still decides the model.
- For the same reason `wait: false` is an error: there is no thread to build a model on in the background. A Web Worker does it (next point), but ending it gives the draws up.
- A call works on the thread that makes it and blocks it until it is done. Call from a Web Worker to keep a page alive; ending that worker is also
  how a fit is stopped from outside. An `AbortSignal` is only looked at when the engine reports its progress, so it stops a fit only if the signal
  was aborted before, or by `onProgress` itself.
- `bartMachineLoad(url)` fetches a model; `bartMachineSave` has no file to write: make a `Blob` of `toBytes()`.
- Models hold memory of the WebAssembly module: call `free()` when a model is no longer needed.

`examples/browser` shows all of this: `npm run build:wasm`, then `npm run example` and open the address it prints. The numbers of the WebAssembly
build are those of the addon, bit for bit: the tests run both against the same reference models.

## Messages

`verbose: true` prints (`console.log`) what R's `verbose = TRUE` prints before a model is built (`bartMachine`, `bartMachineMulticlass`, `bartMachineArr`, `bartMachineCV`, `bartMachineExtended`,
`bartMachineOrdinal`, `bartMachineBcf`), and gives R's warnings with `console.warn`: of columns and levels in new data that the training data did not have (all predictions), and of too few permutations
(`varSelectionByPermute`, `varSelectionByPermuteCv`). It is off by default. The causal, survival, recurrent and hurdle models print nothing when they are fitted,
as in R.

## Errors

A wrong argument rejects (or, for the few functions that are not asynchronous, throws) with a `BartError` whose `code` is `"INVALID"` and whose
message is the engine's; `"INTERRUPTED"` is a fit that `onProgress` stopped. Arguments of the wrong type are `TypeError`s. A model that was freed
cannot be used.

## How to cite

Please cite the article that describes the method and its implementation:

> Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
> 70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)

and, for the method, Chipman, H. A., George, E. I. and McCulloch, R. E. (2010). BART: Bayesian Additive Regression Trees. *The Annals of Applied
Statistics*, 4(1), 266-298.

## Indexing

Indexes are from 0, as JavaScript's: every index the package takes or returns (posterior samples, trees, nodes, leaves, features and columns by
number, rows, chains, folds, the `best` point of `kFoldCv`). In `extractRawNodeData` the first tree is 0, the root is node 0 and `split_feature` counts the
columns of `features` from 0; `leaves` gives the same node numbers. `bartMachineConvergenceDiagnostics` takes and returns rows (and `chains_f`) from 0,
while its printed text numbers rows from 1, as R's does. `depth` is not an index: it counts from 0 at the root. Event codes (1, 2, ... for the
types of event) are labels, not indexes. So are the numbers of folds and regions in the results of the checks of fitted models, from 1 as in R; `nearest` of
`checkExtrapolation` is an index of a row, from 0. `record_time` of the person-time records is from 0 too: the position in the grid `times`, so
`times[record_time]` is the time of a record. `class` of an ordinal model's predictions is from 0, the position in `classes`.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Developing

```
npm install
npm run vendor        # copies the engine from the repository into engine/ (needs python3, and R with BH and dqrng)
npm run build         # the addon, with node-gyp
npm run build:wasm    # the WebAssembly build, with Emscripten
npm test              # both, against the reference models of ../bindings/reference
npm run test:types && npm run docs
```

[TESTED.md](TESTED.md) says what was run, and where. MIT license; the compiled engine contains parts of Boost (BSL 1.0) and
xoshiro (public domain): see `engine/LICENSES`.
