// The log-linear models (Murray 2021): counts (bartMachineCount) and the multiclass method "logit", for the addon and for WebAssembly, against what R gives
// (bindings/reference/log_linear, make_log_linear_reference.R): the bytes of the files, every number exactly and R's texts.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE } from "./helper.js";
import { X as SEVERAL_X, Y as SEVERAL_Y } from "./multiclass.js";
import { listen } from "./studies.js";

const FOLDER = join(REFERENCE, "log_linear");
const [header, ...table] = readFileSync(join(FOLDER, "data.csv"), "utf8").trimEnd().split("\n").map((line) => line.split(","));
const column = (name) => table.map((row) => row[header.indexOf(name)]);
const X = { x1: column("x1").map(Number), x2: column("x2").map(Number), g: column("g") };
const MISSING = { ...X, x2: X.x2.map((v, i) => (i % 3 === 0 ? null : v)) };
const [EXPOSURE, POISSON, NB] = ["exposure", "y_poisson", "y_nb"].map((name) => column(name).map(Number));
const SETTINGS = { numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7 };
const CASES = {
  poisson: [X, POISSON, { exposure: EXPOSURE }],
  negative_binomial: [X, NB, { family: "negative_binomial", exposure: EXPOSURE, priorSd: 0.7, dispersionPrior: [4, 2], confLevel: 0.9 }],
  poisson_missing: [MISSING, POISSON, { useMissingData: true, missingIndicators: true, k: 3, covPriorVec: [1, 2, 1, 1, 1, 1], interactionConstraints: [["x1"], ["x2", "g"]] }],
};
const numbersOf = (name) => Object.fromEntries(readFileSync(join(FOLDER, `${name}.txt`), "utf8").trimEnd().split("\n").map((line) => {
  const [label, ...values] = line.split(" ");
  return [label, values.map((v) => (v === "nan" ? NaN : Number(v)))];
}));
const TEXTS = {};
{
  let name = null;
  for (const line of readFileSync(join(FOLDER, "messages.txt"), "utf8").trimEnd().split("\n")) {
    if (line.startsWith("== ")) TEXTS[(name = line.slice(3))] = [];
    else TEXTS[name].push(line);
  }
}
const trimmed = (lines) => lines.join("\n").replace(/\n+$/, "").split("\n");
const said = (name) => trimmed(TEXTS[name]);
const lines = (text) => trimmed(text.replace(/built in [0-9.]+ secs/, "built in <time> secs").split("\n"));
const file = (name) => readFileSync(join(FOLDER, `${name}.bart`));
const first = (x, k = 10) => Object.fromEntries(Object.entries(x).map(([name, v]) => [name, v.slice(0, k)]));

export function logLinearSuite(name, bart) {
  const flat = (v) => (typeof v === "number" ? [v] : Array.from(v instanceof bart.Matrix || v.data !== undefined ? v.data : v));
  const same = (want, prefix, got) => {
    const names = Object.keys(want).filter((key) => key.startsWith(prefix));
    assert.ok(names.length > 0, prefix);
    for (const key of names) assert.deepEqual(flat(got[key.slice(prefix.length)]), want[key], key);
  };

  describe(`${name}: counts`, () => {
    for (const [kind, [x, y, own]] of Object.entries(CASES)) {
      test(`${kind} is R's, fitted and loaded`, async () => {
        const want = numbersOf(kind), fits = [];
        for (const numThreads of [1, 4]) fits.push(await bart.bartMachineCount(x, y, { ...SETTINGS, ...own, numThreads }));
        const loaded = bart.fromBytes(new Uint8Array(file(kind)));
        for (const model of fits) {
          assert.deepEqual(lines(model.summary()), said(`${kind}.fit`));
          const r = model.fitResults();
          assert.deepEqual(Object.keys(r), kind === "negative_binomial" ? ["dispersion_trace"] : []);
          if (r.dispersion_trace) assert.deepEqual([r.dispersion_trace.rows, flat(r.dispersion_trace)], [101, want.dispersion_trace]);
        }
        assert.deepEqual(lines(loaded.summary()), said(`${kind}.loaded`));
        for (const model of [...fits, loaded]) {
          assert.ok(model instanceof bart.CountModel && model.kind === "count" && Buffer.from(model.toBytes()).equals(file(kind)));
          assert.equal(model.family, own.family ?? "poisson");
          assert.deepEqual(model.roles, ["intensity"]);
          same(want, "expected.", await model.predict(first(x), { exposure: own.exposure?.slice(0, 10), keepDraws: true }));
          const rates = await model.predict(first(x), { confLevel: 0.8, numThreads: 1 });
          assert.ok(!("mean_draws" in rates));
          same(want, "rates.", rates);
          const s = model.summaryValues();
          same(want, "summary.", { ...s, n: s.num_rows });
          assert.deepEqual(flat(s.dispersion), want.dispersion ?? []);
        }
      });
    }
    test("one exposure stands for all rows", async () => {
      const model = bart.fromBytes(new Uint8Array(file("poisson")));
      assert.deepEqual(await model.predict(first(X), { exposure: 10 }), await model.predict(first(X), { exposure: Array(10).fill(10) }));
    });
    test("refusals", async () => {
      const refused = (match, own, y = POISSON, x = X) => assert.rejects(bart.bartMachineCount(x, y, { ...SETTINGS, numThreads: 1, ...own }), match);
      await refused(/whole numbers/, {}, POISSON.map((v) => v + 0.5));
      await refused(/not negative/, {}, POISSON.map((v) => -v));
      await refused(/All counts are 0/, {}, POISSON.map(() => 0));
      await refused(/per row/, {}, POISSON.slice(1));
      await refused(/exposure must be positive/, { exposure: EXPOSURE.map((v) => -v) });
      await refused(/exposure must have a value per row/, { exposure: EXPOSURE.slice(1) });
      await refused(/family/, { family: "binomial" });
      await refused(/priorSd/, { priorSd: 0 });
      await refused(/dispersion_prior/, { dispersionPrior: [0, 3] });
      await refused(/dispersionPrior/, { dispersionPrior: [1] });
      await refused(/does not support sample_k/, { sampleK: true });
      await refused(/does not support num_warm_start/, { numWarmStart: 5 });
      await refused(/does not support dispersed_starts/, { dispersedStarts: true });
      await refused(/error variance/, { q: 0.99 });
      await refused(/not an option of this model/, { logTransform: true });
      await refused(/missing/, {}, POISSON, MISSING);
      const model = bart.fromBytes(new Uint8Array(file("poisson")));
      await assert.rejects(model.predict(first(X), { exposure: 0 }), /positive/);
      await assert.rejects(model.predict({ x1: [0.1] }), /no column/);
      assert.throws(() => bart.HurdleModel.fromBytes(new Uint8Array(file("poisson"))), /count model, not a hurdle/);
    });
  });

  describe(`${name}: multinomial logistic classification`, () => {
    const want = numbersOf("logit"), x = SEVERAL_X, y = SEVERAL_Y;
    test("the model is R's, fitted and loaded", async () => {
      const { value: model, said: printed } = await listen(() => bart.bartMachine(x, y, { ...SETTINGS, multiclassMethod: "logit", verbose: true, numThreads: 1 }));
      assert.deepEqual(printed, said("logit.messages"));
      const fits = [model, await bart.bartMachineMulticlass(x, y, { ...SETTINGS, multiclassMethod: "logit", numThreads: 4 })];
      const loaded = bart.fromBytes(new Uint8Array(file("logit")));
      assert.deepEqual(lines(loaded.summary()), said("logit.loaded"));
      for (const m of fits) {
        assert.deepEqual(lines(m.summary()), said("logit.fit"));
        same(want, "fit.", m.fitResults());
        const d = await m.bartMachineConvergenceDiagnostics(x, { numRows: 5 });
        assert.deepEqual(lines(String(d)), said("logit.convergence"));
        same(want, "convergence.", d.results);
      }
      for (const m of [...fits, loaded]) {
        assert.ok(m instanceof bart.MulticlassModel && m.method === "logit" && m.kind === "multiclass_logit" && Buffer.from(m.toBytes()).equals(file("logit")));
        assert.deepEqual(flat(await m.predict(first(x))), want["probabilities.mean"]);
        assert.deepEqual(flat(await m.bartMachineGetPosterior(first(x))), want["probabilities.draws"]);
        assert.deepEqual(flat(await m.calcCredibleIntervals(first(x))), want.credible_intervals);
        for (const [prefix, type] of [["importance.", "splits"], ["importance_trees.", "trees"]]) {
          const got = m.investigateVarImportance({ type });
          assert.deepEqual(flat(got.byForest), want[`${prefix}by_forest`]);
          assert.deepEqual(got.forests, ["hi", "lo", "mid"]);
        }
        assert.deepEqual(flat((await m.pdPlot(x, "x1", want["pd.values"], { plot: false })).averages), want["pd.draws"]);
        same(want, "errors.", m.summaryValues({ newData: x, newY: [...y].reverse() }));
      }
      const t = await bart.covImportanceTest(x, y, { ...SETTINGS, covariates: "g", numPermutations: 7, multiclassMethod: "logit" });
      assert.deepEqual([[t.fit], Array.from(t.permutedFits), [t.pValue]], [want["test_g.fit"], want["test_g.permuted_fits"], want["test_g.p_value"]]);
    });
    test("cross-validation is R's, and what the method does not take", async () => {
      const { numTrees: _, ...options } = { ...SETTINGS, multiclassMethod: "logit" };
      const { value: cv, said: printed } = await listen(() => bart.bartMachineCV(x, y, { ...options, numTreesCvs: [5, 10], kFolds: 3, foldsVec: want["cv.folds"].map((f) => f - 1),
        verbose: true }));
      assert.deepEqual(printed.slice(0, said("logit.cv").length), said("logit.cv"));
      assert.deepEqual([...new Set(cv.cvStats.k)].sort(), [1, 2, 3.5]);
      assert.equal(cv.model.method, "logit");
      same(want, "cv.", { ...cv.cvStats, folds: Array.from(cv.folds, (f) => f + 1), mean: await cv.model.predict(first(x)) });
      for (const [bad, key] of [[{ sampleK: true }, "sample_k"], [{ numWarmStart: 5 }, "num_warm_start"], [{ dispersedStarts: true }, "dispersed_starts"]]) {
        await assert.rejects(bart.bartMachine(x, y, { ...options, ...bad }), new RegExp(`does not support ${key}`));
        await assert.rejects(bart.bartMachineCV(x, y, { ...options, ...bad, numTreesCvs: [5] }), new RegExp(`does not support ${key}`));
      }
      await assert.rejects(bart.bartMachine(x, y, { ...options, referenceClass: "lo" }), /only/);
      await assert.rejects(bart.bartMachine(x, y, { ...options, classOrder: ["lo", "hi"] }), /only/);
    });
  });
}
