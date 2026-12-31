// wait: false of the models that have several forests or fits, and of cross-validations (background.js has the others), as R's test-background-models.R and
// test-background-cv.R. BACKGROUND_KINDS is also what wasm.test.js tries, where all of them are refused
import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { setTimeout as sleep } from "node:timers/promises";

import { THREADS } from "./helper.js";

const LONG = 400_000; // far more draws than any test waits for
let state = 7;
const uniform = () => {
  state = (Math.imul(state, 1103515245) + 12345) >>> 0;
  return state / 2 ** 32;
};
const normal = () => Math.sqrt(-2 * Math.log(1 - uniform())) * Math.cos(2 * Math.PI * uniform());
const n = 120;
const rows = (f) => Array.from({ length: n }, (_, i) => f(i));
const X = { a: rows(uniform), b: rows(uniform), c: rows(uniform) };
const Y = X.a.map((a) => 5 * a + 0.3 * normal());
const BINARY = Y.map((v) => (v > 2.5 ? "high" : "low"));
const CLASSES = Y.map((v) => v + normal()).map((v) => (v < 1.5 ? "a" : v < 3.5 ? "b" : "c"));
const LEVELS = ["a", "b", "c"];
const VARYING = X.a.map((a, i) => 5 * a + normal() * (X.b[i] > 0.5 ? 3 : 0.1));
const TREATMENT = X.b.map((b) => Number(uniform() < 0.3 + 0.4 * b));
const TIMES = rows(() => 1 + Math.floor(4 * uniform()));
const EVENT = rows(() => Number(uniform() < 0.7)), TYPES = rows((i) => i % 3);
const HISTORIES = TIMES.map((t) => (t > 2 ? [1, 2] : []));
const POSITIVE = Y.map((v, i) => (CLASSES[i] === "a" ? 0 : Math.abs(v) + 0.1));
const COUNTS = X.a.map((a) => Math.floor(6 * a * uniform()));
const SETTINGS = { numTrees: 8, numBurnIn: 20, seed: 3, numThreads: THREADS };

// every kind but the causal ones, and these: functions of the package and the options
export const BACKGROUND_KINDS = {
  ...Object.fromEntries(["sequential", "probit_independent", "probit", "logit"].map((m) => [m, (bart, o) => bart.bartMachine(X, CLASSES, { ...SETTINGS, multiclassMethod: m, ...o })])),
  survival: (bart, o) => bart.bartMachineSurvival(X, TIMES, EVENT, { ...SETTINGS, ...o }),
  competing_risks: (bart, o) => bart.bartMachineCompetingRisks(X, TIMES, TYPES, { ...SETTINGS, ...o }),
  recurrent: (bart, o) => bart.bartMachineRecurrent(X, HISTORIES, TIMES, { ...SETTINGS, ...o }),
  hurdle: (bart, o) => bart.bartMachineHurdle(X, POSITIVE, { ...SETTINGS, ...o }),
  count: (bart, o) => bart.bartMachineCount(X, COUNTS, { ...SETTINGS, family: "negative_binomial", ...o }),
  causal_without_scores: (bart, o) => bart.bartMachineCausal(X, TREATMENT, Y, { ...SETTINGS, propensity: false, ...o }),
};
export const BACKGROUND_CAUSAL = {
  causal: (bart, o) => bart.bartMachineCausal(X, TREATMENT, Y, { ...SETTINGS, ...o }),
  bcf: (bart, o) => bart.bartMachineBcf(X, TREATMENT, Y, { ...SETTINGS, numEffectTrees: 5, ...o }),
};
const ALL = { ...BACKGROUND_KINDS, ...BACKGROUND_CAUSAL };
export const backgroundCv = (bart, y, o) =>
  bart.bartMachineCV(X, y, { numTreesCvs: [4, 8], kCvs: [1, 2], kFolds: 2, numBurnIn: 20, numSamples: 30, seed: 3, numChains: 1, numThreads: THREADS, ...o });

const quiet = { convergence: false };
async function until(build, reached) {
  const end = performance.now() + 60000;
  while (!reached(build.bartMachineProgress(quiet)) && performance.now() < end) await sleep(10);
}
async function stopAfterSamples(build, num = 5) {
  await until(build, (now) => now.numSamplesCompleted >= num);
  return build.bartMachineStop().bartMachineWait();
}
const bytes = (model) => Buffer.from(model.toBytes());
const sameBytes = (a, b) => bytes(a).equals(bytes(b));
function sameModel(a, b) {
  assert.equal(a.constructor, b.constructor);
  assert.ok(sameBytes(a, b), "the models differ");
  if ("fitResults" in a) assert.deepEqual(a.fitResults(), b.fitResults());
  assert.deepEqual(a.classes, b.classes);
}
async function printed(call) {
  const lines = [], { log } = console;
  console.log = (...values) => lines.push(values.join(" "));
  try {
    await call();
  } finally {
    console.log = log;
  }
  return lines.join("\n");
}

export function backgroundKindsSuite(name, bart) {
  const wrong = (call, message, code) => assert.rejects(call, (e) => (message.test(e.message) && (code === undefined || e.code === code)) || assert.fail(`${e.code}: ${e.message}`));

  describe(`${name}: models of several forests built in the background`, () => {
    for (const numChains of [1, 2]) {
      for (const [kind, make] of Object.entries(ALL)) {
        test(`${kind}, ${numChains} chains: the model of a fit that waits`, async () => {
          const build = await make(bart, { numSamples: 31, numChains, wait: false });
          assert.ok(build instanceof bart.BartMachineBuild);
          const model = await build.bartMachineWait();
          assert.equal(await build.bartMachineWait(), model);
          sameModel(model, await make(bart, { numSamples: 31, numChains }));
          const now = build.bartMachineProgress();
          assert.deepEqual([now.progress, now.numSamplesCompleted, now.done, now.stopped], [1, 31, true, false]);
          assert.deepEqual([now.convergence, now.samplingError, now.crossValidated], [null, null, null]);
        });
      }
      for (const [kind, make] of Object.entries(BACKGROUND_KINDS)) {
        test(`${kind}, ${numChains} chains: a stopped model is that of a shorter run`, async () => {
          const build = await make(bart, { numSamples: LONG, numChains, wait: false });
          const model = await stopAfterSamples(build), { numSamples } = model;
          assert.ok(numSamples >= 2 && numSamples < LONG);
          // a chain that had not begun is left out where the forests are updated in turn; the file has no number of chains to ask for, so both are tried
          const shorter = [];
          for (let chains = 1; chains <= numChains; chains++) shorter.push(await make(bart, { numSamples, numChains: chains }));
          sameModel(model, shorter.find((m) => sameBytes(m, model)) ?? shorter.at(-1));
          assert.ok(build.bartMachineProgress().stopped);
        });
      }
    }
    for (const [kind, make] of Object.entries(BACKGROUND_CAUSAL)) {
      test(`${kind}: a stopped model has all of its propensity scores`, async () => {
        // the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
        const model = await stopAfterSamples(await make(bart, { numSamples: kind === "causal" ? 20_000 : LONG, numChains: 1, wait: false }));
        assert.ok(model.numSamples >= 5);
        const fitted = model.fitResults();
        const shorter = await make(bart, { numSamples: model.numSamples, numChains: 1, propensity: fitted.propensity });
        assert.deepEqual(fitted, shorter.fitResults());
        if (kind === "causal") assert.deepEqual((await model.predict(X)).cate_mean, (await shorter.predict(X, { newPropensity: fitted.propensity })).cate_mean);
      });
    }
    test("stopped before there is a model", async () => {
      for (const make of Object.values(BACKGROUND_KINDS)) {
        const build = (await make(bart, { numSamples: 10, numBurnIn: LONG, wait: false })).bartMachineStop();
        await wrong(build.bartMachineWait(), /burn-in/, "FAILED");
        assert.equal(build.bartMachineProgress().failed, false);
      }
      for (const [kind, make] of Object.entries(BACKGROUND_CAUSAL)) { // the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
        const build = await make(bart, { numSamples: LONG, numBurnIn: LONG, numChains: 1, wait: false });
        await wrong(build.bartMachineStop().bartMachineWait(), kind === "causal" ? /propensity scores/ : /propensity scores|burn-in/, "FAILED");
      }
      // the scores are there, but the outcome model is in its burn-in
      const build = await BACKGROUND_CAUSAL.bcf(bart, { numSamples: 10, numBurnIn: LONG, numChains: 1, wait: false });
      await until(build, (now) => now.iterations.get(0, 1) > 0);
      await wrong(build.bartMachineStop().bartMachineWait(), /burn-in/, "FAILED");
    });
    test("the progress of several forests", async () => {
      const builds = [];
      const start = async (kind, options) => {
        builds.push(await ALL[kind](bart, { numChains: 1, wait: false, ...options }));
        return builds.at(-1);
      };
      let build = await start("competing_risks", { numSamples: LONG, numChains: 2 }), now;
      await until(build, ({ numSamplesCompleted }) => numSamplesCompleted > 0);
      assert.match(await printed(() => (now = build.bartMachineProgress({ verbose: true }))), /% of the work/);
      assert.deepEqual([now.models, now.iterations.rows, now.iterations.columns, now.numIterations.length], [["event_1", "event_2"], 2, 2, 2]);
      assert.ok(now.progress > 0 && now.progress < 1 && now.timeRemainingEstimate > 0);
      assert.match(String(build), /background/);
      build = await start("causal", { numSamples: LONG });
      await until(build, ({ iterations }) => iterations.get(0, 0) > 100);
      now = build.bartMachineProgress();
      assert.deepEqual([now.models, now.numSamplesCompleted], [["propensity", "outcome"], 0]);
      assert.ok(now.progress > 0 && now.progress < 0.5);
      assert.deepEqual((await start("sequential", { numSamples: 10 })).bartMachineProgress().models, ["a vs later", "b vs later"]);
      assert.deepEqual((await start("hurdle", { numSamples: 10 })).bartMachineProgress().models, ["zero", "positive"]);
      now = (await start("probit", { numSamples: 10, numChains: 2 })).bartMachineProgress();
      assert.deepEqual([now.models, now.iterations.length, now.numIterations], [null, 2, 25]); // 5 draws in each chain
      for (const b of builds) b.free();
    });
    test("builds that nothing refers to, and freed ones", async () => {
      for (const make of Object.values(ALL)) {
        await make(bart, { numSamples: LONG, wait: false });
        (await make(bart, { numSamples: LONG, wait: false })).free();
      }
    });
    test("mistakes are found at the start", async () => {
      await wrong(bart.bartMachineHurdle(X, rows((i) => (i < 2 ? i + 1 : 0)), { wait: false }), /at least 5 positive/, "INVALID"); // which the engine finds
      for (const make of Object.values(ALL)) {
        await wrong(make(bart, { wait: 0 }), /wait must be a boolean/);
        await wrong(make(bart, { wait: false, onProgress: () => true }), /onProgress/);
        await wrong(make(bart, { wait: false, signal: AbortSignal.timeout(60000) }), /signal/);
        await wrong(make(bart, { wait: false, numTrees: 0 }), /num_trees/, "INVALID");
      }
      await wrong(bart.kFoldCv(X, Y, { k: [2] }, { wait: false }), /wait/); // not a function that builds a model
    });
  });

  describe(`${name}: the convergence of a build`, () => {
    const options = { numTrees: 10, numBurnIn: 20, numSamples: 60, numChains: 2, seed: 3, numThreads: THREADS };
    test("of a regression", async () => {
      const build = await bart.bartMachine(X, Y, { ...options, wait: false }), model = await build.bartMachineWait();
      let now;
      const text = await printed(() => (now = build.bartMachineProgress({ verbose: true })));
      const { diagnostics, numRows, numChains, numDrawsPerChain, every, reason } = now.convergence;
      assert.deepEqual([diagnostics.quantity, numRows, numChains, numDrawsPerChain, every, reason], [["f(x)", "sigma^2"], 50, 2, 30, 1, null]);
      assert.equal(diagnostics.rhat[0], model.summaryValues().rhat);
      assert.deepEqual([diagnostics.essBulk.length, diagnostics.essTail.length], [2, 2]);
      assert.ok(now.samplingError > 0);
      assert.match(text, /Split R-hat \(ESS\): f\(x\) .*; 2 chains of 30 draws\./);
      assert.match(text, /Sampling error of the mean prediction: 0\..* of the variance of y \(2 chains\)\./);
      assert.match(String(build), /Split R-hat/);
      now = build.bartMachineProgress(quiet);
      assert.deepEqual([now.convergence, now.samplingError], [null, null]);
    });
    test("during the burn-in, and of an ordinal model", async () => {
      const early = await bart.bartMachine(X, Y, { ...options, numBurnIn: LONG, wait: false }), first = early.bartMachineProgress();
      assert.deepEqual([first.convergence.reason, first.samplingError], ["too few draws after the burn-in", null]);
      assert.match(String(early), /Split R-hat: not known \(too few draws after the burn-in\)\./);
      early.free();
      const ordinal = await bart.bartMachineOrdinal(X, CLASSES, LEVELS, { ...options, wait: false });
      await ordinal.bartMachineWait();
      const now = ordinal.bartMachineProgress();
      assert.deepEqual([now.convergence.diagnostics.quantity, now.samplingError], [["f(x)"], null]);
      assert.doesNotMatch(String(ordinal), /Sampling error/);
    });
  });

  describe(`${name}: cross-validations in the background`, () => {
    const cases = [
      ["regression", Y, {}], ["regression", Y, { shareModels: false, numCutsCvs: [null, 5], sparseCvs: [true, false] }], ["regression", Y, { sampleKCvs: [false, true], numChains: 2 }],
      ["regression", Y, { search: "random", searchBudget: 3, alphaCvs: [0.5, 0.95] }], ["regression", Y, { search: "halving", searchBudget: 3 }],
      ["regression", Y, { search: "bayesopt", searchBudget: 4 }], ["regression", Y, { cvChainShare: 0.5 }], ["regression", Y, { lossFunction: "log_density" }],
      ["binary", BINARY, {}], ["binary", BINARY, { lossFunction: "misclassification" }],
      ["varying", VARYING, { heteroskedasticCvs: [false, true] }], ["regression", Y, { heteroskedasticCvs: [false, true] }], ["varying", VARYING, { heteroskedastic: true, variancePriorSd: 0.4 }],
      ["log", Y.map((v) => Math.exp(v / 5)), { responseTransform: "log" }], ["log", VARYING.map((v) => Math.exp(v / 5)), { responseTransform: "log", heteroskedasticCvs: [false, true] }],
      ["ordinal", CLASSES, { levels: LEVELS }], ["ordinal", CLASSES, { levels: LEVELS, search: "random", searchBudget: 3 }],
      ["classes", CLASSES, {}], ["classes", CLASSES, { multiclassMethod: "sequential", lossFunction: "log" }],
      // the default number of draws is 1500 if k is drawn, else 1000
      ["binary", BINARY, { numTreesCvs: [4], kCvs: [2], sampleKCvs: [true, false], numSamples: undefined }],
    ];
    const same = (a, b) => {
      sameModel(a.model, b.model);
      assert.deepEqual({ ...a, model: null }, { ...b, model: null });
    };
    for (const [kind, y, options] of cases) {
      test(`${kind} ${JSON.stringify(options)}: what one that waits gives`, async () => {
        const build = await backgroundCv(bart, y, { ...options, wait: false }), fit = await build.bartMachineWait();
        assert.equal(await build.bartMachineWait(), fit);
        same(fit, await backgroundCv(bart, y, options));
        const now = build.bartMachineProgress();
        assert.deepEqual([now.progress, now.crossValidated, now.numSamplesCompleted, now.numSamples, now.convergence], [1, 1, fit.model.numSamples, fit.model.numSamples, null]);
      });
    }
    test("stopped during it", async () => {
      let build;
      assert.equal(await printed(async () => (build = await backgroundCv(bart, Y, { numSamples: LONG, wait: false, verbose: true }))), "bartMachine cross-validates in the background...");
      const now = build.bartMachineProgress();
      assert.ok(now.crossValidated < 1 && now.numSamplesCompleted === 0);
      await wrong(build.bartMachineStop().bartMachineWait(), /during the cross-validation/, "FAILED");
      build = await backgroundCv(bart, Y, { numSamples: LONG, heteroskedasticCvs: [false, true], wait: false }); // before the kind of model is chosen
      await wrong(build.bartMachineStop().bartMachineWait(), /during the cross-validation/, "FAILED");
    });
    for (const [y, own] of [[Y, {}], [VARYING, { heteroskedastic: true, numVarianceTrees: 5 }]]) {
      test(`stopped after it: ${JSON.stringify(own)}`, async () => {
        // few and short chains in the folds, so that the last model is the long one
        const { model, cvStats } = await stopAfterSamples(await backgroundCv(bart, y, { numSamples: LONG, cvChainShare: 0.0001, wait: false, ...own }));
        assert.ok(model.numSamples >= 5 && model.numSamples < LONG);
        assert.equal(cvStats.k.length, own.heteroskedastic ? 4 : 12);
        const best = Object.fromEntries(["k", "nu", "q", "alpha"].map((name) => [name, cvStats[name][0]]));
        const shorter = await (own.heteroskedastic ? bart.bartMachineExtended : bart.bartMachine)(X, y,
          { numTrees: cvStats.num_trees[0], numBurnIn: 20, numSamples: model.numSamples, seed: 3, numChains: 1, numThreads: THREADS, ...best, ...own });
        assert.ok(sameBytes(model, shorter));
      });
    }
    test("mistakes are found at the start", async () => {
      await wrong(backgroundCv(bart, Y, { kCvs: [-1], wait: false }), /./, "INVALID");
      await wrong(backgroundCv(bart, CLASSES, { search: "random", wait: false }), /grid only/, "INVALID");
      await wrong(backgroundCv(bart, Y, { wait: 0 }), /wait must be a boolean/);
      await wrong(backgroundCv(bart, Y, { wait: false, onProgress: () => true }), /onProgress/);
      await wrong(backgroundCv(bart, BINARY, { lossFunction: "log_density", wait: false }), /./, "INVALID");
    });
  });
}
