// The tests of the package, for the addon (node.test.js) and for WebAssembly (wasm.test.js): suite(name, api, what differs)
import assert from "node:assert/strict";
import { mkdtempSync, readFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, test } from "node:test";

import { SMALL, X, Y, reference } from "./helper.js";

const same = (actual, expected) => assert.deepEqual(Array.from(actual), expected);
const rejects = (promise, pattern, code = "INVALID") =>
  assert.rejects(promise, (e) => {
    assert.match(e.message, pattern);
    assert.equal(e.code, code, e.message);
    return true;
  });

export function suite(name, bart, { threaded }) {
  async function check(model, ref, numThreads) {
    const expected = ref.predictions;
    assert.equal(model.classification, ref.classification);
    same(await model.predict(ref.x, { numThreads }), expected.mean);
    const credible = await model.calcCredibleIntervals(ref.x, { numThreads });
    same(credible.column(0), expected.credible_lower);
    same(credible.column(1), expected.credible_upper);
    if (ref.classification) {
      await rejects(model.calcPredictionIntervals(ref.x), /prediction intervals are not possible/);
    } else {
      const future = await model.calcPredictionIntervals(ref.x, { numThreads });
      same(future.column(0), expected.prediction_lower);
      same(future.column(1), expected.prediction_upper);
    }
    same(model.getSigsqs(), ref.sigsqs);
    assert.deepEqual((await model.bartMachineGetPosterior(ref.x, { numThreads })).row(0), ref.posteriorRow1);
    assert.deepEqual([...model.features], Object.keys(ref.splitCounts));
    const counts = model.getVarCountsOverChain();
    model.features.forEach((feature, j) => same(counts.column(j), ref.splitCounts[feature]));
  }

  describe(`${name}: the reference models`, () => {
    for (const kind of ["regression", "classification"]) {
      const ref = reference(kind);
      for (const numThreads of [1, 4]) {
        test(`${kind} is reproduced with ${numThreads} threads`, async () => {
          const model = await bart.bartMachine(ref.x, ref.y, { ...ref.options, numThreads });
          await check(model, ref, numThreads);
          assert.ok(Buffer.from(model.toBytes()).equals(ref.bytes), "saving gives the bytes of model.bart");
        });
      }
      // the fit and 2 replicates (R's bartMachineArr(fit, R = 3)), averaged: R's predict_bartMachineArr, bit for bit
      test(`an array of ${kind} models reproduces R's`, async () => {
        const models = await bart.bartMachineArr(ref.x, ref.y, 3, { ...ref.options, numThreads: 2 });
        assert.equal(models.length, 3);
        assert.ok(Buffer.from(models[0].toBytes()).equals(ref.bytes));
        assert.ok(!Buffer.from(models[1].toBytes()).equals(Buffer.from(models[2].toBytes())));
        same(await bart.predictBartMachineArr(models, ref.x), ref.arrayPredictions);
      });
      // summary of the reference fit (1 thread) and of model.bart loaded: R's print(model), line for line, the build time masked
      test(`the summary of ${kind} is R's`, async () => {
        const mask = (text) => text.replace(/built in [0-9.]+ (secs|mins)/g, "built in TIME");
        const file = (name) => mask(readFileSync(ref.path.replace("model.bart", name), "utf8"));
        const labels = ref.classification ? ["1", "0"] : null;
        const model = await bart.bartMachine(ref.x, ref.y, { ...ref.options, numThreads: 1 });
        assert.equal(model.numRows, ref.y.length);
        assert.equal(mask(model.summary({ labels })), file("summary_fit.txt"));
        if (ref.classification) {
          assert.equal(model.summary(), model.summary({ labels: ["1", "0"] }));
          assert.equal(mask(model.summary({ labels, probRuleClass: 0.7 })), file("summary_fit_prob_rule_0.7.txt"));
        }
        const loaded = bart.fromBytes(new Uint8Array(ref.bytes));
        assert.equal(loaded.numRows, 0);
        assert.equal(mask(loaded.summary({ labels })), file("summary_loaded.txt"));
        assert.match(Object.prototype.toString.call(loaded), /bartmachine.BartMachine/);
      });
      test(`the file of ${kind} loads`, async () => {
        const model = bart.fromBytes(new Uint8Array(ref.bytes));
        await check(model, ref, 1);
        assert.ok(Buffer.from(model.toBytes()).equals(ref.bytes));
        assert.deepEqual([model.numTrees, model.numSamples], [10, 100]);
        assert.deepEqual(model.columns.map((c) => [c.name, c.levels]), [["x1", null], ["x2", null], ["group", ["blue", "green", "red"]]]);
      });
      test(`predictions for test data of ${kind}`, async () => {
        const model = bart.fromBytes(new Uint8Array(ref.bytes)), { mean } = ref.predictions;
        if (!ref.classification) {
          const got = await model.bartPredictForTestData(ref.x, ref.y);
          assert.deepEqual(got, { yHat: Float64Array.from(mean), ...bart.regressionErrors(ref.y, mean), e: Float64Array.from(ref.y, (v, i) => v - mean[i]) });
          return;
        }
        for (const probRuleClass of [0.5, 0.7]) {
          const got = await model.bartPredictForTestData(ref.x, ref.y.map(Number), { probRuleClass });
          const errors = bart.classificationErrors(ref.y.map(Number), mean, { probRuleClass });
          assert.deepEqual(got, { yHat: mean.map((p) => (p > probRuleClass ? "1" : "0")), pHat: Float64Array.from(mean), ...errors });
        }
        await rejects(model.bartPredictForTestData(ref.x, ref.y.map(() => "maybe")), /levels the model was not trained on: maybe\. Drop those rows/);
      });
      test(`the version 1 file of ${kind} loads`, async () => {
        const v1 = readFileSync(ref.path.replace("model.bart", "model_v1.bart"));
        const model = bart.fromBytes(new Uint8Array(v1));
        await check(model, ref, 1);
        if (ref.classification) {
          assert.equal(model.classes, null); // neither has labels
          const v2 = readFileSync(ref.path.replace("model.bart", "model_v2.bart"));
          assert.ok(Buffer.from(model.toBytes()).equals(v2) && Buffer.from(bart.fromBytes(new Uint8Array(v2)).toBytes()).equals(v2), "it saves as version 2");
          for (const old of [v1, v2]) {
            assert.ok(Buffer.from(bart.fromBytes(new Uint8Array(old), { classes: [0, 1] }).toBytes()).equals(ref.bytes), "with labels as model.bart");
          }
        } else {
          assert.ok(Buffer.from(model.toBytes()).equals(ref.bytes), "it saves as version 2");
        }
        assert.ok(Buffer.from(model.toBytes({ version: 1 })).equals(v1), "and as version 1");
        await rejects(Promise.resolve().then(() => model.toBytes({ version: 3 })), /version/);
      });
      test(`${kind} from records is the same model`, async () => {
        const records = ref.y.map((_, i) => ({ x1: ref.x.x1[i], x2: ref.x.x2[i], group: ref.x.group[i] }));
        const model = await bart.bartMachine(records, Float64Array.from(ref.y), { ...ref.options, numThreads: 1 });
        assert.ok(Buffer.from(model.toBytes()).equals(ref.bytes));
        same(await model.predict(new Map([["group", ref.x.group], ["x2", Float64Array.from(ref.x.x2)], ["x1", ref.x.x1]])), ref.predictions.mean);
      });
    }
  });

  describe(`${name}: models`, () => {
    let model, bytes;
    test("a fit", async () => {
      model = await bart.bartMachine(X, Y, SMALL);
      bytes = Buffer.from(model.toBytes());
    });

    test("versions and defaults", async () => {
      assert.match(bart.engineVersion(), /^\d+\.\d+\.\d+$/);
      // the package's major.minor is the engine's (2.4.x holds the engine of 2.4); the patch number is the package's own
      const { version } = JSON.parse(readFileSync(new URL("../package.json", import.meta.url), "utf8"));
      assert.deepEqual(version.split(".").slice(0, 2), bart.engineVersion().split(".").slice(0, 2));
      const defaults = bart.defaultOptions();
      assert.deepEqual([defaults.numTrees, defaults.mhProbSteps, defaults.seed, defaults.sparse, defaults.sSqY], [50, [2.5, 2.5, 4], null, -1, "mse"]);
      assert.ok(Buffer.from((await bart.bartMachine(X, Y, { ...defaults, ...SMALL })).toBytes()).equals(bytes));
    });

    test("results have the documented shapes", async () => {
      assert.deepEqual([...model.features], ["x1", "x2", "x3"]);
      const draws = await model.bartMachineGetPosterior(X);
      assert.deepEqual([draws.rows, draws.columns], [80, 40]);
      const mean = await model.predict(X);
      assert.ok(Math.abs(draws.row(3).reduce((a, b) => a + b) / 40 - mean[3]) < 1e-9);
      const credible = await model.calcCredibleIntervals(X, { confLevel: 0.5 }), future = await model.calcPredictionIntervals(X, { confLevel: 0.5 });
      const width = (ends) => ends.column(1).reduce((a, b) => a + b) - ends.column(0).reduce((a, b) => a + b);
      assert.ok(width(future) > width(credible) && credible.column(0).every((low, i) => low <= credible.get(i, 1)));
      const simulated = await model.calcPredictionIntervals(X, { confLevel: 0.5, numDrawsPerRow: 50 });
      assert.notDeepEqual(simulated.data, future.data);
      assert.equal(model.getSigsqs().length, 40);
      const shares = model.getVarPropsOverChain();
      assert.ok(Math.abs(Object.values(shares).reduce((a, b) => a + b) - 1) < 1e-12 && shares.x1 > shares.x2 && shares.x1 > shares.x3);
      const counts = model.interactionCounts();
      assert.deepEqual([counts.rows, counts.columns, counts.get(2, 0), counts.toArrays().length], [3, 3, 0, 3]);
      const convergence = model.convergence();
      assert.ok(convergence.rhat > 0.9 && convergence.essBulk > 0 && convergence.essTail > 0);
      assert.match(Object.prototype.toString.call(model), /regression, 10 trees, 40 draws, 3 features/);
    });

    test("partial dependence", async () => {
      const { averages: draws, values, figure } = await model.pdPlot(X, "x1", [0.1, 0.9], { confLevel: 0.9 });
      assert.deepEqual([Array.from(values), figure.description[0].panels.length], [[0.1, 0.9], 1]);
      assert.deepEqual([draws.rows, draws.columns], [2, 40]);
      const sum = (row) => row.reduce((a, b) => a + b);
      assert.ok(sum(draws.row(1)) > sum(draws.row(0)) + 40);
      const columnMajor = Float64Array.from({ length: 240 }, (_, i) => X[i % 80][Math.floor(i / 80)]);
      assert.deepEqual((await model.pdPlot(new bart.Matrix(columnMajor, 80, 3), 0, Float64Array.of(0.1, 0.9))).averages.data, draws.data);
      const without = await model.pdPlot(X, "x1", [0.1, 0.9], { plot: false });
      assert.deepEqual([without.figure, without.averages.data], [null, draws.data]);
      for (const wrong of ["x9", 3, -1, 0.5]) await rejects(model.pdPlot(X, wrong, [1]), /there is no feature/);
      await rejects(model.pdPlot(X, 0, []), /no value/);
    });

    test("every option is used", async () => {
      const changes = {
        numTrees: 11, numBurnIn: 21, numSamples: 42, alpha: 0.5, beta: 1, k: 3, q: 0.75, nu: 10, mhProbSteps: [1, 1, 1], numChains: 1, thin: 2, numCuts: 5,
        dispersedStarts: true, changeAnyNode: true, sampleK: 1, sparse: false, numWarmStart: 2, sSqY: "var", sigSqEst: 5, seed: 4, covPriorVec: [1, 5, 1],
        interactionConstraints: [["x1"], [1, 2]],
      };
      for (const [option, value] of Object.entries(changes)) {
        assert.ok(!Buffer.from((await bart.bartMachine(X, Y, { ...SMALL, [option]: value })).toBytes()).equals(bytes), option);
      }
      const missing = X.map((row, i) => (i % 5 === 0 ? [row[0], null, row[2]] : row));
      assert.deepEqual([...(await bart.bartMachine(missing, Y, { ...SMALL, useMissingData: true, missingIndicators: true })).features], ["x1", "x2", "x3", "M_x2"]);
      const levels = { x: X.map((row) => row[0]), f: X.map((_, i) => `level ${i % 7}`) };
      assert.deepEqual([...(await bart.bartMachine(levels, Y, { ...SMALL, factorOrders: 3 })).features], ["x", "f_order_1", "f_order_2", "f_order_3"]);
      assert.deepEqual(Object.keys(bart.defaultOptions()).sort(), [...Object.keys(changes), "useMissingData", "missingIndicators", "factorOrders", "keepLeafYAvg", "responseTransform", "quantile", "nonparametricErrors", "errorPrior", "constantVarianceShare"].sort());
      // keepLeafYAvg keeps the averages of the leaves in memory only (for extractRawNodeData): the model's bytes are the same
      assert.ok(Buffer.from((await bart.bartMachine(X, Y, { ...SMALL, keepLeafYAvg: true })).toBytes()).equals(bytes));
    });

    test("missing values and levels of new data", async () => {
      const loaded = bart.fromBytes(new Uint8Array(reference("classification").bytes));
      const full = { x1: [0.5025, 0.5, 0.1, 0.7], x2: [0.1026, 0.2, 0.3, 0.3], group: [undefined, "red", "green", "blue"] };
      const together = await loaded.predict(full);
      for (let i = 0; i < 4; i++) {
        const one = Object.fromEntries(Object.entries(full).map(([column, values]) => [column, [values[i]]]));
        assert.equal((await loaded.predict(one))[0], together[i]);
      }
      const unseen = await loaded.predict([{ x1: 0.5025, x2: 0.1026, group: "violet" }]);
      assert.notEqual(unseen[0], together[0]);
      assert.equal((await loaded.predict([{ x1: 0.5025, x2: 0.1026, group: "another" }]))[0], unseen[0]);
      assert.equal((await loaded.predict([{ x1: 0.5025, x2: 0.1026, group: null }]))[0], together[0]);
    });

    test("levels are sorted by their bytes and not as JavaScript sorts", async () => {
      const f = X.map((_, i) => ["\u{1F600}", "\uFF5A", "a", "Z"][i % 4]); // an emoji is after U+FF5A in UTF-8 and before it in UTF-16
      const sorted = await bart.bartMachine({ f, ok: X.map((_, i) => i % 2 === 0) }, Y, SMALL);
      assert.deepEqual(sorted.columns.map((c) => c.levels), [["Z", "a", "\uFF5A", "\u{1F600}"], null]);
    });

    test("classes", async () => {
      const middle = Y.reduce((a, b) => a + b) / Y.length;
      const labels = Y.map((v) => (v > middle ? "yes" : "no"));
      const classifier = await bart.bartMachine(X, labels, SMALL);
      assert.deepEqual([...classifier.classes], ["no", "yes"]);
      const predicted = await classifier.predictClass(X);
      assert.ok(predicted.filter((label, i) => label === labels[i]).length > 64);
      assert.deepEqual([...(await bart.bartMachine(X, labels, { ...SMALL, positiveClass: "no" })).classes], ["yes", "no"]);
      assert.deepEqual([...(await bart.bartMachine(X, Y.map((v) => v > middle), SMALL)).classes], [false, true]);
      const numbers = await bart.bartMachine(X, Y.map((v) => (v > middle ? 10 : 9)), { ...SMALL, classification: true });
      assert.deepEqual([...numbers.classes], [9, 10]);
      assert.ok(Buffer.from(numbers.toBytes({ version: 2 })).equals(Buffer.from(classifier.toBytes({ version: 2 }))));
      // the file has the labels
      const saved = classifier.toBytes(), loaded = bart.fromBytes(saved);
      assert.deepEqual([...loaded.classes], ["no", "yes"]);
      assert.deepEqual(await loaded.predictClass(X), predicted);
      assert.ok(Buffer.from(loaded.toBytes()).equals(Buffer.from(saved)));
      // labels that contradict it; the same again have their types
      assert.throws(() => bart.fromBytes(saved, { classes: ["yes", "no"] }), /the classes of the model are "yes", whose probability it predicts, and "no".*in the other order/);
      assert.throws(() => bart.fromBytes(saved, { classes: ["a", "b"] }), /the labels given are "b" and "a"/);
      assert.deepEqual([...bart.fromBytes(numbers.toBytes()).classes], ["9", "10"]);
      assert.deepEqual([...bart.fromBytes(numbers.toBytes(), { classes: [9, 10] }).classes], [9, 10]);
      const other = await bart.bartMachine(X, Y.map((v) => (v > middle ? "\u662f \u{1F333}" : "")), SMALL);
      assert.deepEqual([...bart.fromBytes(other.toBytes()).classes], ["", "\u662f \u{1F333}"]);
      // a file without labels
      const plain = classifier.toBytes({ version: 2 }), unnamed = bart.fromBytes(plain);
      assert.equal(unnamed.classes, null);
      assert.ok(Buffer.from(unnamed.toBytes()).equals(Buffer.from(plain)));
      await rejects(unnamed.predictClass(X), /no labels of its classes/);
      const named = bart.fromBytes(plain, { classes: ["no", "yes"] });
      assert.deepEqual(await named.predictClass(X), predicted);
      assert.ok(Buffer.from(named.toBytes()).equals(Buffer.from(saved)));
      // damaged labels: "9" and "10" end the file of `numbers`
      const text = (s) => [s.length, 0, 0, 0, 0, 0, 0, 0, ...s];
      const head = [...numbers.toBytes()].slice(0, -27);
      const damaged = (labels) => bart.fromBytes(Uint8Array.from([...head, labels.length, 0, 0, 0, 0, 0, 0, 0, ...labels.flatMap(text)]));
      assert.deepEqual([...damaged([[98], [97]]).classes], ["a", "b"]);
      for (const labels of [[], [[97]], [[97], [98], [99]], [[97], [97]], [[97], [255]], [[97, 0, 98], [97]]]) assert.throws(() => damaged(labels), /label/);
      assert.throws(() => bart.fromBytes(Uint8Array.from([...head, 2, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 97, 0, 0, 1, 0, 0, 0, 0, 0, 97])), /cut short/);
      await rejects(bart.bartMachine(X, Y.map(() => "a")), /two classes, and has 1/);
      await rejects(bart.bartMachine(X, labels, { positiveClass: "maybe" }), /positiveClass/);
      assert.throws(() => bart.fromBytes(model.toBytes(), { classes: ["a", "b"] }), /no classes/);
    });

    test("files", async () => {
      const path = join(mkdtempSync(join(tmpdir(), "bartmachine-")), "model.bart");
      if (!threaded) {
        await assert.rejects(model.bartMachineSave(path), /no files/);
        return;
      }
      await model.bartMachineSave(path);
      assert.ok(readFileSync(path).equals(bytes));
      same(await (await bart.bartMachineLoad(path)).predict(X), Array.from(await model.predict(X)));
      await assert.rejects(bart.bartMachineLoad("there is no such file"), { code: "ENOENT" });
    });

    test("cross-validation", async () => {
      const folds = X.map((_, i) => i % 4); // from 0
      const cv = await bart.kFoldCv(X, Y, { k: [1, 2, 3], numTrees: [5, 10] }, { ...SMALL, kFolds: 4, foldsVec: folds });
      assert.deepEqual([cv.points.length, cv.points[1], cv.predictions.rows, cv.predictions.columns], [6, { k: 1, numTrees: 10 }, 80, 6]);
      const one = await bart.kFoldCv(X, Y, {}, { ...SMALL, kFolds: 4, foldsVec: folds, numThreads: 1 });
      assert.deepEqual(one.points, [{}]);
      assert.deepEqual(one.predictions.column(0), cv.predictions.column(3)); // k = 2 and 10 trees are the options
      await rejects(bart.kFoldCv(X, Y, { thin: [1] }), /cannot be in the grid/);
      await rejects(bart.kFoldCv(X, Y, {}, { ...SMALL, kFolds: 3, foldsVec: folds }), /fold must be/); // 3 is not a fold
      await rejects(bart.kFoldCv(X, Y, {}, { ...SMALL, kFolds: 4, foldsVec: folds.map((f) => f + 1) }), /fold must be/);
      // a list of points is the same as the product grid that has them, in any order
      const listed = await bart.kFoldCv(X, Y, [{ numTrees: 10, k: 1 }, { k: 3, numTrees: 5 }], { ...SMALL, kFolds: 4, foldsVec: folds, numThreads: 1 });
      assert.deepEqual(listed.points, [{ numTrees: 10, k: 1 }, { k: 3, numTrees: 5 }]);
      assert.deepEqual(listed.predictions.column(0), cv.predictions.column(1));
      assert.deepEqual(listed.predictions.column(1), cv.predictions.column(4));
      // nu and q in pairs, as R's nu_q_cvs: the pairs alone, not their product
      const pairs = await bart.kFoldCv(X, Y, [{ nu: 3, q: 0.9 }, { nu: 10, q: 0.75 }], { ...SMALL, kFolds: 4, foldsVec: folds, numThreads: 1 });
      assert.equal(pairs.predictions.columns, 2);
      await rejects(bart.kFoldCv(X, Y, []), /no points/);
      await rejects(bart.kFoldCv(X, Y, [{ k: 1 }, { nu: 3 }]), /same names/);
      await rejects(bart.kFoldCv(X, Y, [{ thin: 1 }]), /cannot be in the grid/);
    });

    test("permutation test", async () => {
      const result = await bart.covImportanceTest(X, Y, { ...SMALL, covariates: "x1", numPermutations: 19 });
      assert.deepEqual([result.pValue, result.permutedFits.length], [0.05, 19]);
      assert.ok(result.fit > Math.max(...result.permutedFits));
      assert.ok((await bart.covImportanceTest(X, Y, { ...SMALL, covariates: ["x2", 2], numPermutations: 9 })).pValue > 0.1);
      assert.equal((await bart.covImportanceTest(X, Y, { ...SMALL, numPermutations: 9 })).pValue, 0.1);
      await rejects(bart.covImportanceTest(X, Y, { covariates: "x7" }), /there is no column/);
      // stopAlpha (R's stop_alpha): the test of x2, which does not matter, stops once 2 permuted models fit at least as well
      const early = await bart.covImportanceTest(X, Y, { ...SMALL, covariates: "x2", numPermutations: 19, stopAlpha: 0.1 });
      assert.ok(early.permutedFits.length < 19 && early.pValue > 0.1);
    });

    test("variable selection", async () => {
      const { numTrees, numThreads, ...options } = SMALL;
      const chosen = await bart.varSelectionByPermute(X, Y, { numReplicates: 3, numPermutations: 30, numTrees, numThreads, model: options });
      assert.deepEqual(Object.keys(chosen.inclusionProportions), ["x1", "x2", "x3"]);
      for (const rule of [chosen.local, chosen.globalMax, chosen.globalSe]) assert.ok(rule.includes("x1"));
      await assert.rejects(bart.varSelectionByPermute(X, Y, { seed: 1 }), /go into "model"/);
    });

    test("errors", async () => {
      const cases = [
        [() => bart.bartMachine(X, Y, { numTrees: 0 }), /num_trees must be at least 1/],
        [() => bart.bartMachine(X, Y, { numTrees: 2.5 }), /num_trees must be an integer/],
        [() => bart.bartMachine(X, Y, { seed: 2 ** 40 }), /seed must be an integer/],
        [() => bart.bartMachine(X, Y, { factorOrders: -1 }), /factor_orders/],
        [() => bart.bartMachine(X, Y, { sSqY: "ols" }), /s_sq_y/],
        [() => bart.bartMachine(X, Y.slice(1)), /80 rows and the response 79/],
        [() => bart.bartMachine({ a: [1, 2], b: [1] }, [1, 2]), /different lengths/],
        [() => bart.bartMachine([[1, 2], [1]], [1, 2]), /same length/],
        [() => bart.bartMachine(X, [null, ...Y.slice(1)]), /response has missing/],
        [() => bart.bartMachine(X, [NaN, ...Y.slice(1)]), /response has missing or infinite/],
        [() => bart.bartMachine([[null, 1, 2], ...X.slice(1)], Y), /set use_missing_data/],
        [() => model.predict([[1, null, 2]]), /without use_missing_data/],
        [() => model.predict([[1, 2]]), /2 columns and the model was built with 3/],
        [() => model.predict({ x1: [1], x3: [1] }), /no column "x2"/],
        [() => model.predict({ x1: [1], x2: ["a"], x3: [1] }), /must not be a factor/],
        [() => model.predict([]), /data are empty/],
        [() => model.calcCredibleIntervals(X, { confLevel: 95 }), /conf_level/],
      ];
      for (const [call, pattern] of cases) await rejects(call(), pattern);
      await assert.rejects(bart.bartMachine(X, Y, { trees: 1 }), TypeError);
      await assert.rejects(bart.bartMachine(X, Y, { num_trees: 1 }), /there is no option num_trees/);
      await assert.rejects(bart.bartMachine(X, Y, { numTrees: "many" }), /numTrees must be a number/);
      await assert.rejects(bart.bartMachine({ a: [1, "b"] }, [1, 2]), /only numbers/);
      await assert.rejects(bart.bartMachine(5, [1, 2]), TypeError);
      assert.throws(() => bart.fromBytes(new TextEncoder().encode("something else")), (e) => e instanceof bart.BartError && e.code === "INVALID" && /not a file/.test(e.message));
      assert.throws(() => bart.fromBytes(model.toBytes().subarray(0, bytes.length - 9)), /damaged/);
      assert.throws(() => bart.fromBytes("text"), TypeError);
    });

    test("a model that was freed", async () => {
      const copy = bart.fromBytes(model.toBytes());
      const running = copy.predict(X); // goes on with the trees it holds
      copy.free();
      copy.free();
      same(await running, Array.from(await model.predict(X)));
      assert.throws(() => copy.toBytes(), (e) => e instanceof bart.BartError && /the model was freed/.test(e.message));
      assert.throws(() => copy.getSigsqs(), /the model was freed/);
      await rejects(copy.predict(X), /the model was freed/);
      assert.equal(copy.numTrees, 10); // what was read before stays
    });

    const LONG = { ...SMALL, numSamples: 1_000_000 };

    test("the progress function reports and stops a fit", async () => {
      const shares = [];
      await bart.bartMachine(X, Y, { ...SMALL, numSamples: 20000, onProgress: (share) => void shares.push(share) });
      assert.ok(shares.length > 0 && shares.every((s, i) => s >= 0 && s <= 1 && (i === 0 || s >= shares[i - 1])));
      await rejects(bart.bartMachine(X, Y, { ...LONG, onProgress: () => false }), /stopped/, "INTERRUPTED");
      const broken = () => {
        throw new RangeError("of the user");
      };
      await assert.rejects(bart.bartMachine(X, Y, { ...LONG, onProgress: broken }), (e) => e instanceof RangeError && e.message === "of the user");
    });

    test("an AbortSignal stops a fit", async () => {
      await assert.rejects(bart.bartMachine(X, Y, { ...LONG, signal: AbortSignal.abort() }), { name: "AbortError" });
      if (threaded) {
        const start = performance.now();
        await assert.rejects(bart.bartMachine(X, Y, { ...LONG, signal: AbortSignal.timeout(300) }), { name: "TimeoutError" });
        assert.ok(performance.now() - start < 5000);
        const controller = new AbortController();
        const many = Array.from({ length: 200 }, () => X).flat();
        const predictions = Array.from({ length: 20 }, () => model.predict(many, { numThreads: 1, signal: controller.signal }));
        controller.abort(new Error("enough")); // while some run and the others wait for a thread
        const results = await Promise.allSettled(predictions);
        assert.ok(results.every((r) => r.status === "rejected" && r.reason.message === "enough"));
      } else {
        // with one thread the signal is seen when the engine reports: here it is raised by the progress function
        const controller = new AbortController();
        await assert.rejects(bart.bartMachine(X, Y, { ...LONG, signal: controller.signal, onProgress: () => controller.abort() }), { name: "AbortError" });
      }
      assert.equal((await model.predict(X)).length, 80);
    });

    if (threaded) {
      test("JavaScript goes on during a fit, and fits run side by side", async () => {
        let ticks = 0;
        const timer = setInterval(() => ticks++, 5);
        const models = await Promise.all([1, 2, 3].map(() => bart.bartMachine(X, Y, { ...SMALL, numSamples: 20000, numThreads: 1 })));
        clearInterval(timer);
        assert.ok(ticks > 0);
        assert.ok(Buffer.from(models[0].toBytes()).equals(Buffer.from(models[2].toBytes())));
      });
    }
  });
}
