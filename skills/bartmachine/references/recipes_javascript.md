# bartMachine recipes in JavaScript (the `bartmachine` package, 2.4.0)

The JavaScript package (a Node addon, and WebAssembly for browsers) runs the engine of R's bartMachine: for the same data, options and seed
it gives R's numbers bit for bit, and its model files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's
names in camelCase (`numTrees`, `numBurnIn`, `numSamples`, `confLevel`, `probRuleClass`), `numThreads` instead of
`set_bart_machine_num_cores()`. Long calls return promises. Data are an array of rows (arrays, or objects with named columns), or an object
of columns. Every block below is run, in order, as one ES module by `scripts/dev/run test-lang javascript`.

## 0. Setup and example data

```javascript
import * as bart from "bartmachine";
import assert from "node:assert";
import { tmpdir } from "node:os";
import { join } from "node:path";

let state = 1;                                         // a small seeded generator, so that every run is the same
const uniform = () => (state = (Math.imul(state, 1103515245) + 12345) >>> 0) / 2 ** 32;
const normal = () => Math.sqrt(-2 * Math.log(1 - uniform())) * Math.cos(2 * Math.PI * uniform());
const n = 200;
const X = Array.from({ length: n }, () => ({ x1: uniform(), x2: uniform(), x3: uniform(), g: "abc"[Math.floor(3 * uniform())] }));
const y = X.map((r) => 10 * Math.sin(Math.PI * r.x1 * r.x2) + 20 * (r.x3 - 0.5) ** 2 + normal());
const [xTrain, yTrain, xTest, yTest] = [X.slice(0, 150), y.slice(0, 150), X.slice(150), y.slice(150)];
```

## 1. Regression: fit, predict, intervals

```javascript
const model = await bart.bartMachine(xTrain, yTrain, { seed: 1, numThreads: 2 });     // defaults: 50 trees, 250 burn-in, 1000 samples
console.log(model.summary());                                                 // R's print(), line for line
const yHat = await model.predict(xTest);
const ci = await model.calcCredibleIntervals(xTest, { confLevel: 0.95 });         // rows x 2: the interval of f(x)
const pi = await model.calcPredictionIntervals(xTest, { confLevel: 0.95 });       // rows x 2: the interval of a new y
for (let i = 0; i < xTest.length; i++) assert(pi.get(i, 0) <= ci.get(i, 0) && ci.get(i, 1) <= pi.get(i, 1));
const checked = await model.bartPredictForTestData(xTest, yTest);                 // the predictions and their errors in one call
assert(checked.yHat.every((v, i) => v === yHat[i]));
console.log("test RMSE", checked.rmse);
```

## 2. Classification

```javascript
const labels = X.map((r) => (r.x1 + 0.2 * normal() > 0.5 ? "high" : "low"));
const classifier = await bart.bartMachine(xTrain, labels.slice(0, 150), { positiveClass: "high", seed: 1 });   // probabilities of "high"
const pHigh = await classifier.predict(xTest);
assert(Array.from(pHigh).every((p) => p >= 0 && p <= 1));
const level = X.map((r) => (r.x1 < 1 / 3 ? "low" : r.x1 < 2 / 3 ? "mid" : "high"));                   // three classes: multiclass (multiclassMethod: "logit": logistic)
const multi = await bart.bartMachine(xTrain, level.slice(0, 150), { numTrees: 20, seed: 1 });
assert((await multi.predict(xTest)).toArrays().every((row) => Math.abs(row.reduce((a, b) => a + b) - 1) < 1e-9));
console.log(multi.investigateVarImportance().mean);                             // which features split; .figure() draws it
await multi.pdPlot(xTrain, "x1", [0.2, 0.8]);                                   // averages (values x draws x classes) and a figure
```

## 3. Tuning by cross-validation

```javascript
const cv = await bart.kFoldCv(xTrain, yTrain, { numTrees: [20, 50], k: [2, 3] }, { kFolds: 5, seed: 1 });
console.log(cv.errors.rmse, "best", cv.points[cv.best]);              // R's errors of the out-of-fold predictions; best: the point, from 0
```

R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of trying them all:

```javascript
const tuned = await bart.bartMachineCV(xTrain, yTrain, { numTreesCvs: [20, 50], kCvs: [2, 3], nuQCvs: [[3, 0.9]], kFolds: 3, seed: 1 });
console.log(tuned.cvStats);                                             // the settings tried, best first
assert.equal(tuned.model.numTrees, tuned.cvStats.num_trees[0]);         // tuned.model is a model of all rows, like any other
const searched = await bart.bartMachineCV(xTrain, yTrain, { numTreesCvs: [20, 50], kCvs: [2, 5], kFolds: 3, search: "random", searchBudget: 4, seed: 1 });
console.log(searched.cvTrials);                                         // also search: "halving" or "bayesopt"
```

## 4. Which predictors matter

```javascript
const importance = await bart.investigateVarImportance(xTrain, yTrain, { numReplicates: 5, seed: 1 });
console.log(importance.mean);
const chosen = await bart.varSelectionByPermute(xTrain, yTrain, { numReplicates: 5, numPermutations: 20, model: { seed: 1 } });
console.log("selected (local rule):", chosen.local);
const testX3 = await bart.covImportanceTest(xTrain, yTrain, { covariates: "x3", numPermutations: 20, seed: 1 });
console.log("p-value for x3:", testX3.pValue);
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```javascript
const chosenCv = await bart.varSelectionByPermuteCv(xTrain, yTrain, { kFolds: 3, numReplicates: 2, numPermutations: 20, model: { seed: 1 } });
console.log(chosenCv.bestMethod, chosenCv.importantVarsCv);
console.log(model.getVarPropsOverChain({ type: "trees" }), model.splitProbabilities());
```

## 5. Convergence

```javascript
const chains = await bart.bartMachine(xTrain, yTrain, { seed: 1, numChains: 4 });
console.log(chains.summary({ newData: xTest, newY: yTest }));   // R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
console.log(String(await chains.bartMachineConvergenceDiagnostics(xTrain)));   // R's text; a model of three or more classes has it too
```

The assumptions about the noise (R's `check_assumption_*()`), where a small p-value speaks against them, and the numbers of R's `summary()`, `tidy()` and `glance()`:

```javascript
console.table((await chains.checkAssumptionHomoskedasticity(xTrain, { numPermutations: 19, seed: 1 })).table);           // constant variance
console.table((await chains.checkAssumptionIndependence({ groups: xTrain.map((r) => r.g), bartPermutations: 19, seed: 1 })).table);    // also order and coordinates
console.table(chains.checkAssumptionErrorNormality().table);
console.log(chains.summaryValues().rmse, chains.glance()["r.squared"], chains.tidy()[0]);
```

Is the model right? R's checks of fitted models, of any kind of model; they predict out of fold, or new data (`{ newData, newY }`, with `null` for the training data):

```javascript
const calibration = await chains.checkCalibration(xTrain, { kFolds: 3, seed: 1 });   // small p-values speak against the predictive distributions
console.log(String(calibration));                                                  // R's text; .table has the numbers, .figure R's plot
const largest = (values) => Math.max(...values);                                    // a statistic of your own
console.table((await chains.checkPosteriorPredictive(xTrain, { statistics: ["variance", { largest }], seed: 1 })).table);
console.table((await chains.checkSystematicErrorRegions(xTrain, { kFolds: 3, seed: 1 })).table);   // where the predictions are too low or too high
const unlike = (await chains.checkExtrapolation(xTrain, xTest)).table.filter((row) => row.flagged);     // new rows unlike the training data
console.log(unlike.length, (await chains.logPredictiveDensity(null, { newData: xTest, newY: yTest })).table[0].mean);
// checkSurvivalPredictions() and checkCausalAssumptions() are for those models
assert(calibration.table.every((row) => row.p_value >= 0) && calibration.figure.png().length > 0);
```

## 6. Partial dependence

```javascript
const sorted = xTrain.map((r) => r.x1).sort((a, b) => a - b);
const values = [0.1, 0.3, 0.5, 0.7, 0.9].map((q) => sorted[Math.round(q * (sorted.length - 1))]);
const { averages: pd, figure } = await model.pdPlot(xTrain, "x1", values);   // values x draws, and R's plot (plot: false: none)
assert(figure.png().length > 0);
assert.equal(pd.rows, values.length);
console.log(values.map((v, i) => (pd.row(i).reduce((a, b) => a + b) / pd.columns).toFixed(2)));
```

## 7. R's messages and warnings

```javascript
await bart.bartMachine(xTrain, yTrain, { seed: 1, numTrees: 10, verbose: true });                // prints what R prints before the sampler starts
await model.predict(xTest.map((r) => ({ ...r, g: "d" })), { verbose: true });            // console.warn: a level that the training data did not have
```

## 8. Saving and loading (the file R and every other language reads)

```javascript
const path = join(tmpdir(), `recipes-${process.pid}.bart`);
await model.bartMachineSave(path);                                   // in R: bart_machine_load(path)
const loaded = await bart.bartMachineLoad(path);
assert((await loaded.predict(xTest)).every((v, i) => v === yHat[i]));
```

## 9. Causal effects of a binary treatment

```javascript
const z = X.map((r) => (uniform() < 1 / (1 + Math.exp(-3 * (r.x1 - 0.5))) ? 1 : 0));   // more likely when x1 is large
const yObs = y.map((v, i) => v + z[i] * (1 + 2 * X[i].x2));                           // effect 1 + 2 x2, average 2
const causal = await bart.bartMachineCausal(X, z, yObs, { seed: 1, numTrees: 50 });
console.log(causal.estimates());                                                       // ATE, ATT, ATC
const cate = (await causal.predict(xTest)).cate_mean;
assert.equal(cate.length, xTest.length);
```

## 10. Survival, competing risks and recurrent events

```javascript
const time = X.map((r) => Math.ceil((-Math.log(1 - uniform()) / Math.exp(-2 + r.x1)) * 10));
const censor = X.map(() => 5 + Math.floor(55 * uniform()));
const obsTime = time.map((t, i) => Math.min(t, censor[i]));
const event = time.map((t, i) => (t <= censor[i] ? 1 : 0));
const survival = await bart.bartMachineSurvival(X, obsTime, event, { numTimePoints: 15, seed: 1, numTrees: 50 });
const curves = await survival.predict(xTest.slice(0, 3));       // survival_mean, rmst_mean, median_estimate, ...
console.log(Object.keys(curves));
const cause = event.map((e, i) => (e === 0 ? 0 : X[i].x2 > 0.5 ? 1 : 2));
const risks = await bart.bartMachineCompetingRisks(X, obsTime, cause, { numTimePoints: 15, seed: 1, numTrees: 50 });
const endTime = X.map(() => 10 + Math.floor(20 * uniform()));
const eventTimes = endTime.map((e, i) => Array.from({ length: e }, (_, t) => t + 1).filter(() => uniform() < 0.05 + 0.2 * X[i].x1));
const recurrent = await bart.bartMachineRecurrent(X, eventTimes, endTime, { seed: 1, numTrees: 50 });
```

## 11. Zeros and positive values: hurdle models

```javascript
const amount = X.map((r) => (uniform() < 1 / (1 + Math.exp(-2 * (2 * r.x1 - 1))) ? Math.exp(1 + r.x2 + 0.5 * normal()) : 0));
const hurdle = await bart.bartMachineHurdle(xTrain, amount.slice(0, 150), { seed: 1, numTrees: 50 });
const h = await hurdle.predict(xTest);                // mean with intervals, prob_zero, positive_mean
assert(Array.from(h.prob_zero).every((p) => p >= 0 && p <= 1));
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

```javascript
const grouped = await bart.bartMachineExtended(xTrain, yTrain, { linearCovariates: ["x2"], randomIntercepts: "g", seed: 1, numTrees: 50 });
console.log(grouped.getLinearPart().beta.column(0).slice(0, 5));      // draws of the coefficient of x2; also random_intercepts and tau_sq
const ep = await grouped.predict(xTest);                           // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
assert(ep.prediction_lower.every((v, i) => v <= ep.lower[i]));
const noisy = await bart.bartMachineExtended(xTrain, yTrain, { heteroskedastic: true, seed: 1, numTrees: 50 });
assert.equal((await noisy.bartMachineGetSdPosterior(xTest)).rows, xTest.length);          // draws of the noise's standard deviation, rows x draws
const free = await bart.bartMachine(xTrain, yTrain, { nonparametricErrors: true, seed: 1, numTrees: 50 }); // errors of any distribution, the same at every x
assert.equal((await free.getErrorDensity()).density.length, 201);                        // their density at grid; the prediction intervals are of the same mixture
const aft = await bart.bartMachineExtended(X, obsTime.map(Math.log), { censored: event.map((e) => e === 0), seed: 1, numTrees: 50 });   // accelerated failure time
assert.equal((await aft.bartMachineAftSurvival(xTest, [5, 10, 20])).survival_mean.rows, 3);                                                 // times x rows
const ordered = await bart.bartMachineOrdinal(xTrain, level.slice(0, 150), ["low", "mid", "high"], { seed: 1, numTrees: 50 });           // from the lowest level
assert.equal((await ordered.predict(xTest)).class_probs.columns, 3);
console.log(await ordered.predictClass(xTest.slice(0, 5)), ordered.getCutpoints().columns);
const q90 = await bart.bartMachine(xTrain, yTrain, { quantile: 0.9, seed: 1, numTrees: 50 });   // the 0.9 quantile of y instead of its mean; k is 5 by default here
assert((await q90.bartPredictForTestData(xTest, yTest)).check_loss > 0);                       // instead of rmse; no prediction intervals
```

## 13. A Bayesian causal forest

```javascript
const forest = await bart.bartMachineBcf(X, z, yObs, { seed: 1, numTrees: 50, numEffectTrees: 20, numBurnIn: 250 });   // defaults: 200, 50, 500
console.log(forest.estimates());                                                                                // ATE, ATT, ATC
assert.equal((await forest.bcfEffects(xTest)).cate_mean.length, xTest.length);
```

## 14. Counts: Poisson and negative binomial models

```javascript
const years = X.map(() => 1 + 3 * uniform());             // the exposure of each row: the time, or the population, that its count is of
const claims = X.map((r, i) => Math.floor(years[i] * Math.exp(r.x1 + r.x2) + uniform()));
const counts = await bart.bartMachineCount(xTrain, claims.slice(0, 150), { exposure: years.slice(0, 150), family: "negative_binomial", seed: 1, numTrees: 50 });
const c = await counts.predict(xTest, { exposure: 10 });  // of a new count over 10 years: mean, lower, upper, pi_lower, pi_upper, prob_zero
assert(Array.from(c.mean).every((m, i) => c.pi_lower[i] <= m && m <= c.pi_upper[i]));
```

## 15. Building in the background: progress, and stopping early

For a fit of minutes or hours: `wait: false` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bartMachineStop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bartMachineWait` fails.
The other functions that build a model have it too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.
In Node only: in a browser `wait: false` is an error, as WebAssembly has one thread there; run the fit in a Web Worker instead.

```javascript
const build = await bart.bartMachine(xTrain, yTrain, { numSamples: 1_000_000, numChains: 2, seed: 1, numThreads: 2, wait: false });
while (build.bartMachineProgress({ convergence: false }).numSamplesCompleted < 1000) { // without the convergence, which takes longer
  await new Promise((resolve) => setTimeout(resolve, 10));                             // or other work
}
const soFar = build.bartMachineProgress();                // also timeRemainingEstimate (minutes), convergence (R-hat so far), done
console.log(soFar.progress, soFar.samplingError);
build.bartMachineStop();                                  // enough; leave it out for all draws
const early = await build.bartMachineWait();              // waits for the end, and gives the model
assert(early.numSamples > 0 && early.numSamples < 1_000_000 && (await early.predict(xTest)).length === xTest.length);
```
