# bartMachine recipes in JavaScript (the `bartmachine` package, 2.3.0)

The JavaScript package (a Node addon, and WebAssembly for browsers) runs the engine of R's bartMachine: for the same data, options and seed
it gives R's numbers bit for bit, and its model files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's
names in camelCase (`numTrees`, `numBurnIn`, `numSamples`, `confLevel`), `probRule` for `prob_rule_class`, `numThreads` instead of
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
const model = await bart.fit(xTrain, yTrain, { seed: 1, numThreads: 2 });     // defaults: 50 trees, 250 burn-in, 1000 samples
console.log(model.summary());                                                 // R's print(), line for line
const yHat = await model.predict(xTest);
const ci = await model.credibleIntervals(xTest, { confLevel: 0.95 });         // rows x 2: the interval of f(x)
const pi = await model.predictionIntervals(xTest, { confLevel: 0.95 });       // rows x 2: the interval of a new y
for (let i = 0; i < xTest.length; i++) assert(pi.get(i, 0) <= ci.get(i, 0) && ci.get(i, 1) <= pi.get(i, 1));
console.log("test RMSE", bart.regressionErrors(yTest, yHat).rmse);
```

## 2. Classification

```javascript
const labels = X.map((r) => (r.x1 + 0.2 * normal() > 0.5 ? "high" : "low"));
const classifier = await bart.fit(xTrain, labels.slice(0, 150), { positiveClass: "high", seed: 1 });   // probabilities of "high"
const pHigh = await classifier.predict(xTest);
assert(Array.from(pHigh).every((p) => p >= 0 && p <= 1));
const level = X.map((r) => (r.x1 < 1 / 3 ? "low" : r.x1 < 2 / 3 ? "mid" : "high"));                   // three classes: multiclass
const multi = await bart.fit(xTrain, level.slice(0, 150), { numTrees: 20, seed: 1 });
assert((await multi.predict(xTest)).toArrays().every((row) => Math.abs(row.reduce((a, b) => a + b) - 1) < 1e-9));
console.log(multi.varImportance().mean);                             // which features split; .figure() draws it
await multi.partialDependence(xTrain, "x1", [0.2, 0.8]);             // values x draws x classes; plots.partialDependence draws it
```

## 3. Tuning by cross-validation

```javascript
const cv = await bart.crossValidate(xTrain, yTrain, { numTrees: [20, 50], k: [2, 3] }, { numFolds: 5, seed: 1 });
console.log(cv.errors.rmse, "best", cv.points[cv.best]);              // R's errors of the out-of-fold predictions; best: the point, from 0
```

R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of trying them all:

```javascript
const tuned = await bart.fitCv(xTrain, yTrain, { numTreesCvs: [20, 50], kCvs: [2, 3], nuQCvs: [[3, 0.9]], numFolds: 3, seed: 1 });
console.log(tuned.cvStats);                                             // the settings tried, best first
assert.equal(tuned.model.numTrees, tuned.cvStats.num_trees[0]);         // tuned.model is a model of all rows, like any other
const searched = await bart.fitCv(xTrain, yTrain, { numTreesCvs: [20, 50], kCvs: [2, 5], numFolds: 3, search: "random", searchBudget: 4, seed: 1 });
console.log(searched.cvTrials);                                         // also search: "halving" or "bayesopt"
```

## 4. Which predictors matter

```javascript
const importance = await bart.varImportance(xTrain, yTrain, { numReplicates: 5, seed: 1 });   // R's investigate_var_importance
console.log(importance.mean);
const chosen = await bart.selectVariables(xTrain, yTrain, { numReplicates: 5, numPermutations: 20, model: { seed: 1 } });
console.log("selected (local rule):", chosen.local);
const testX3 = await bart.permutationTest(xTrain, yTrain, { columns: "x3", numPermutations: 20, seed: 1 });   // R's cov_importance_test
console.log("p-value for x3:", testX3.pValue);
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```javascript
const chosenCv = await bart.selectVariablesCv(xTrain, yTrain, { numFolds: 3, numReplicates: 2, numPermutations: 20, model: { seed: 1 } });
console.log(chosenCv.bestMethod, chosenCv.importantVarsCv);             // R's var_selection_by_permute_cv
console.log(model.inclusionProportions({ countTrees: true }), model.splitProbabilities());
```

## 5. Convergence

```javascript
const chains = await bart.fit(xTrain, yTrain, { seed: 1, numChains: 4 });
const c = chains.convergence();          // R-hat and effective sample sizes
console.log(c);
if (c.rhat > 1.05) console.log("not converged: raise numBurnIn and numSamples");
console.log(String(await chains.convergenceDiagnostics(xTrain)));   // R's text; a model of three or more classes has it too
```

The assumptions about the noise (R's `check_assumption_*()`), where a small p-value speaks against them, and the numbers of R's `summary()`, `tidy()` and `glance()`:

```javascript
console.table((await chains.checkAssumptionHomoskedasticity(xTrain, { numPermutations: 19, seed: 1 })).table);           // constant variance
console.table((await chains.checkAssumptionIndependence({ groups: xTrain.map((r) => r.g), bartPermutations: 19, seed: 1 })).table);    // also order and coordinates
console.table(chains.checkAssumptionErrorNormality().table);
console.log(chains.summaryValues().rmse, chains.glance()["r.squared"], chains.tidy()[0]);
```

## 6. Partial dependence

```javascript
const sorted = xTrain.map((r) => r.x1).sort((a, b) => a - b);
const values = [0.1, 0.3, 0.5, 0.7, 0.9].map((q) => sorted[Math.round(q * (sorted.length - 1))]);
const pd = await model.partialDependence(xTrain, "x1", values);      // values x draws
assert.equal(pd.rows, values.length);
console.log(values.map((v, i) => (pd.row(i).reduce((a, b) => a + b) / pd.columns).toFixed(2)));
```

## 7. R's messages and warnings

```javascript
await bart.fit(xTrain, yTrain, { seed: 1, numTrees: 10, verbose: true });                // prints what R prints before the sampler starts
await model.predict(xTest.map((r) => ({ ...r, g: "d" })), { verbose: true });            // console.warn: a level that the training data did not have
```

## 8. Saving and loading (the file R and every other language reads)

```javascript
const path = join(tmpdir(), `recipes-${process.pid}.bart`);
await model.save(path);                                   // in R: bart_machine_load(path)
const loaded = await bart.load(path);
assert((await loaded.predict(xTest)).every((v, i) => v === yHat[i]));
```

## 9. Causal effects of a binary treatment

```javascript
const z = X.map((r) => (uniform() < 1 / (1 + Math.exp(-3 * (r.x1 - 0.5))) ? 1 : 0));   // more likely when x1 is large
const yObs = y.map((v, i) => v + z[i] * (1 + 2 * X[i].x2));                           // effect 1 + 2 x2, average 2
const causal = await bart.fitCausal(X, z, yObs, { seed: 1, numTrees: 50 });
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
const survival = await bart.fitSurvival(X, obsTime, event, { numTimePoints: 15, seed: 1, numTrees: 50 });
const curves = await survival.predict(xTest.slice(0, 3));       // survival_mean, rmst_mean, median_estimate, ...
console.log(Object.keys(curves));
const cause = event.map((e, i) => (e === 0 ? 0 : X[i].x2 > 0.5 ? 1 : 2));
const risks = await bart.fitCompetingRisks(X, obsTime, cause, { numTimePoints: 15, seed: 1, numTrees: 50 });
const endTime = X.map(() => 10 + Math.floor(20 * uniform()));
const eventTimes = endTime.map((e, i) => Array.from({ length: e }, (_, t) => t + 1).filter(() => uniform() < 0.05 + 0.2 * X[i].x1));
const recurrent = await bart.fitRecurrent(X, eventTimes, endTime, { seed: 1, numTrees: 50 });
```

## 11. Zeros and positive values: hurdle models

```javascript
const amount = X.map((r) => (uniform() < 1 / (1 + Math.exp(-2 * (2 * r.x1 - 1))) ? Math.exp(1 + r.x2 + 0.5 * normal()) : 0));
const hurdle = await bart.fitHurdle(xTrain, amount.slice(0, 150), { seed: 1, numTrees: 50 });
const h = await hurdle.predict(xTest);                // mean with intervals, prob_zero, positive_mean
assert(Array.from(h.prob_zero).every((p) => p >= 0 && p <= 1));
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

```javascript
const grouped = await bart.fitExtended(xTrain, yTrain, { linearCovariates: ["x2"], randomIntercepts: "g", seed: 1, numTrees: 50 });
console.log(grouped.linearPart().beta.column(0).slice(0, 5));      // draws of the coefficient of x2; also random_intercepts and tau_sq
const ep = await grouped.predict(xTest);                           // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
assert(ep.prediction_lower.every((v, i) => v <= ep.lower[i]));
const aft = await bart.fitExtended(X, obsTime.map(Math.log), { censored: event.map((e) => e === 0), seed: 1, numTrees: 50 });   // accelerated failure time
assert.equal((await aft.aftSurvival(xTest, [5, 10, 20])).survival_mean.rows, 3);                                                 // times x rows
const ordered = await bart.fitOrdinal(xTrain, level.slice(0, 150), ["low", "mid", "high"], { seed: 1, numTrees: 50 });           // from the lowest level
assert.equal((await ordered.predict(xTest)).class_probs.columns, 3);
console.log(await ordered.predictClass(xTest.slice(0, 5)), ordered.cutpoints().columns);
```

## 13. A Bayesian causal forest

```javascript
const forest = await bart.fitBcf(X, z, yObs, { seed: 1, numTrees: 50, numEffectTrees: 20, numBurnIn: 250 });   // R's bart_machine_bcf; defaults: 200, 50, 500
console.log(forest.estimates());                                                                                // ATE, ATT, ATC
assert.equal((await forest.predict(xTest)).cate_mean.length, xTest.length);                                     // R's bcf_effects
```
