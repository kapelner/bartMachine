// Multiclass classification against bindings/reference/multiclass, for the addon and for WebAssembly: fitted with its data and settings each method
// gives the bytes of <method>.bart and the numbers of the "fit." lines; loaded, every other number of <method>_predictions.txt, exactly.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE, typed } from "./helper.js";

const FOLDER = join(REFERENCE, "multiclass");
export const METHODS = ["sequential", "probit_independent", "probit"];
const camel = (name) => name.replace(/_([a-z])/g, (_, c) => c.toUpperCase());

const [header, ...lines] = readFileSync(join(FOLDER, "data.csv"), "utf8").trimEnd().split("\n").map((line) => line.split(","));
const DATA = Object.fromEntries(header.map((name, j) => [name, lines.map((row) => row[j])]));
export const X = { x1: DATA.x1.map(Number), x2: DATA.x2.map(Number), g: DATA.g };
export const Y = DATA.y;
// options.txt: name=value lines; lines with a colon are notes (the classes, and the settings of a method, e.g. "sequential: class_order lo, mid, hi")
export const COMMON = {};
const NOTES = {};
for (const line of readFileSync(join(FOLDER, "options.txt"), "utf8").trim().split("\n")) {
  if (line.includes(":")) {
    const [key, value] = line.split(":");
    NOTES[key.trim()] = value.trim();
  } else {
    const [name, value] = line.split("=");
    COMMON[camel(name)] = Number(value);
  }
}
Object.assign(COMMON, typed(COMMON));
export function methodOptions(method) {
  if (!(method in NOTES)) return {};
  const [name, ...rest] = NOTES[method].split(" ");
  const labels = rest.join(" ").split(",").map((v) => v.trim());
  return { [camel(name)]: name === "class_order" ? labels : labels[0] };
}
function expected(method) {
  return Object.fromEntries(readFileSync(join(FOLDER, `${method}_predictions.txt`), "utf8").trim().split("\n").map((line) => {
    const [label, ...values] = line.split(" ");
    return [label, values.map(Number)];
  }));
}
const first = Object.fromEntries(Object.entries(X).map(([k, v]) => [k, v.slice(0, 10)]));
const same = (a, b) => Buffer.from(a).equals(Buffer.from(b));

export function multiclassSuite(name, bart, { threaded }) {
  const many = threaded ? 4 : 1;
  const fit = (method, extra = {}) => bart.bartMachineMulticlass(X, Y, { multiclassMethod: method, ...methodOptions(method), ...COMMON, numThreads: 1, ...extra });

  describe(`${name}: multiclass classification`, () => {
    for (const method of METHODS) {
      const bytes = readFileSync(join(FOLDER, `${method}.bart`));
      test(`fitting ${method} gives the bytes and fit results of the reference`, async () => {
        const want = expected(method);
        for (const numThreads of [1, many]) {
          const model = await fit(method, { numThreads });
          assert.ok(same(model.toBytes(), bytes), `${numThreads} threads`);
          const r = model.fitResults();
          for (const key of ["p_hat_train", "counts", "misclassified", "brier", "log_loss"]) {
            assert.deepEqual(Array.from(r[key] instanceof bart.Matrix ? r[key].data : r[key]), want[`fit.${key}`], key);
          }
        }
      });
      test(`loading ${method} gives every number of the reference`, async () => {
        const model = bart.fromBytes(new Uint8Array(bytes));
        assert.ok(model instanceof bart.MulticlassModel);
        assert.equal(model.method, method);
        assert.equal(model.kind, `multiclass_${method}`);
        assert.deepEqual([...model.classes], ["hi", "lo", "mid"]);
        assert.deepEqual(model.fitResults(), {});
        const want = expected(method);
        for (const numThreads of [1, many]) {
          assert.deepEqual(Array.from((await model.predict(first, { numThreads })).data), want["probabilities.mean"]);
          assert.deepEqual(Array.from((await model.bartMachineGetPosterior(first, { numThreads })).data), want["probabilities.draws"]);
          assert.deepEqual(Array.from((await model.calcCredibleIntervals(first, { confLevel: 0.95, numThreads })).data), want.credible_intervals);
        }
      });
      test(`the summary of ${method} is R's`, async () => {
        const mask = (text) => text.replace(/built in [0-9.]+ (secs|mins)/, "built in TIME");
        const file = (which) => readFileSync(join(FOLDER, `summary_${method}_${which}.txt`), "utf8");
        assert.equal(mask((await fit(method)).summary()), mask(file("fit")));
        const loaded = bart.fromBytes(new Uint8Array(bytes));
        assert.equal(loaded.summary(), file("loaded"));
        loaded.free();
        assert.throws(() => loaded.summary(), /freed/);
      });
    }

    test("what a model holds", async () => {
      const model = await fit("probit");
      assert.deepEqual([model.numClasses, model.numSamples, model.numTrees], [3, 100, 10]);
      assert.equal(model.referenceClass, "lo");
      assert.equal(model.covariances().length, 2 * 2 * 100);
      assert.deepEqual((await fit("sequential")).classOrder, ["lo", "mid", "hi"]);
      const labels = await model.predictClass(first);
      assert.ok(labels.every((l) => model.classes.includes(l)));
      const known = await model.bartPredictForTestData(X, Y), inSample = model.fitResults();
      assert.deepEqual(Object.keys(known), ["yHat", "pHat", "counts", "misclassified", "brier", "log_loss"]);
      assert.deepEqual([known.yHat, known.pHat.data, known.counts.data], [await model.predictClass(X), (await model.predict(X)).data, inSample.counts.data]);
      for (const key of ["misclassified", "brier", "log_loss"]) assert.ok(Math.abs(known[key][0] - inSample[key][0]) <= 1e-12 * inSample[key][0], key);
      await assert.rejects(model.bartPredictForTestData(first, Array(10).fill("nope")), /levels the model was not trained on: nope/);
      const errors = model.errors(Y.slice(0, 10), await model.predict(first));
      assert.equal(Array.from(errors.counts.data).reduce((a, b) => a + b, 0), 10);
      assert.match(Object.prototype.toString.call(model), /3 classes/);
      model.free();
      assert.throws(() => model.toBytes(), /freed/);
    });

    test("fit makes a multiclass model for three classes", async () => {
      const model = await bart.bartMachine(X, Y, { ...COMMON, numThreads: 1 });
      assert.ok(model instanceof bart.MulticlassModel);
      assert.equal(model.method, "probit_independent");
      assert.ok(same(model.toBytes(), readFileSync(join(FOLDER, "probit_independent.bart"))));
      const numbers = await bart.bartMachine(X, Y.map((v) => ({ hi: 3, lo: 1, mid: 2 })[v]), { classification: true, ...COMMON, numSamples: 20, numThreads: 1 });
      assert.deepEqual([...numbers.classes], [1, 2, 3]);
    });

    test("refusals", async () => {
      await assert.rejects(bart.bartMachineMulticlass(X, Y.map((_, i) => (i % 2 ? "a" : "b"))), /at least 3/);
      await assert.rejects(bart.bartMachineMulticlass(X, Y, { multiclassMethod: "sequential", classOrder: ["lo", "nope"] }), /not a class/);
      await assert.rejects(bart.bartMachineMulticlass(X, Y, { classOrder: ["lo", "mid", "hi"], ...COMMON, numThreads: 1 }), /class_order is only/);
      await assert.rejects(bart.bartMachineMulticlass(X, Y, { multiclassMethod: "softmax" }), /multiclassMethod must be one of/);
      await assert.rejects(bart.bartMachine(X, Y.map((_, i) => i), { multiclassMethod: "probit" }), /three or more/);
      await assert.rejects(bart.bartMachineMulticlass({ ...X, x1: [NaN, ...X.x1.slice(1)] }, Y, { ...COMMON, numThreads: 1 }), /missing/);
      assert.throws(() => bart.CausalModel.fromBytes(new Uint8Array(readFileSync(join(FOLDER, "probit.bart")))), /multiclass/);
      assert.throws(() => bart.fromBytes(new Uint8Array(readFileSync(join(FOLDER, "probit.bart"))), { classes: ["a", "b"] }), /labels/);
    });

    test("progress and stopping", async () => {
      const shares = [];
      // long enough to report: on a fast machine a short fit ends before its first report
      await fit("sequential", { numSamples: 20000, onProgress: (share) => { shares.push(share); } });
      assert.ok(shares.length > 0);
      await assert.rejects(fit("probit", { numSamples: 100000, onProgress: () => false }), (e) => e.code === "INTERRUPTED");
    });
  });
}
