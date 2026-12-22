// Messages, cross-validation, the search for hyperparameters, tree counts, split probabilities, the scaled projection weights and the diagnostics of
// multiclass models, against what R gives (bindings/reference/studies, make_studies_reference.R): numbers exactly, but the scaled weights to 1e-10, and
// texts line for line. For the addon and for WebAssembly: studiesSuite(name, api, what differs)
import assert from "node:assert/strict";
import { join } from "node:path";
import { after, describe, test } from "node:test";
import { readFileSync } from "node:fs";

import { FOLDER as REFERENCE, SMALL, THREADS, X, Y, reference } from "./helper.js";
import { first, same, valuesFile } from "./diagnostics.js";
import { COMMON, METHODS, X as SEVERAL_X, Y as SEVERAL_Y, methodOptions } from "./multiclass.js";

const FOLDER = join(REFERENCE, "studies");
const TEXTS = {};
{
  let name = null;
  for (const line of readFileSync(join(FOLDER, "messages.txt"), "utf8").trimEnd().split("\n")) {
    if (line.startsWith("== ")) TEXTS[(name = line.slice(3))] = [];
    else TEXTS[name].push(line);
  }
}
const lines = (text) => text.replace(/\n+$/, "").split("\n");

export const refused = (promise, pattern, type = "INVALID") =>
  assert.rejects(promise, (e) => {
    assert.match(e.message, pattern);
    if (type === TypeError) assert.ok(e instanceof TypeError, e.message);
    else assert.equal(e.code, type, e.message);
    return true;
  });

// What f() prints and warns; the tests of a file run one after the other
export async function listen(f) {
  const { log, warn } = console;
  const said = [], warned = [];
  console.log = (text) => said.push(...lines(text));
  console.warn = (text) => warned.push(text);
  try {
    return { value: await f(), said, warned };
  } finally {
    Object.assign(console, { log, warn });
  }
}

// The results of a file, with those that were compared
function expectedOf(kind) {
  const values = valuesFile(join(FOLDER, `${kind}.txt`));
  const compared = new Set();
  return {
    values,
    names: (prefix) => Object.keys(values).filter((name) => name.startsWith(prefix)),
    check(name, actual) {
      compared.add(name);
      same(actual, values[name], name);
    },
    all: () => assert.deepEqual(Object.keys(values).filter((name) => !compared.has(name)), [], "every result is compared"),
    compared,
  };
}

const MORE = { alphaCvs: [0.95, 0.5], numCutsCvs: [null, 20] };
const fromOne = (folds) => folds.map((f) => f + 1);

export function studiesSuite(name, bart, { threaded }) {
  for (const kind of ["regression", "classification"]) {
    describe(`${name}: the studies of ${kind} are R's`, () => {
      const ref = reference(kind);
      const expected = expectedOf(kind);
      const { numTrees, ...rest } = ref.options;
      const options = { ...rest, numThreads: THREADS };
      const regression = kind === "regression";
      const grid = { numTreesCvs: [5, 10], kCvs: [2, 3], numFolds: 3, ...(regression ? { nuQCvs: [[3, 0.9], [10, 0.75]] } : {}) };
      const fit = () => bart.fit(ref.x, ref.y, { ...options, numTrees });
      after(() => {
        if (!process.execArgv.some((a) => a.includes("test-name-pattern"))) expected.all();
      });

      test("crossValidate", async () => {
        for (const [prefix, numChains] of [["k_fold", 2], ["k_fold_one_chain", null]]) {
          // without numChains a classification has a chain per thread, and the reference has two
          for (const numThreads of numChains === null ? [2] : threaded ? [1, 3] : [1]) {
            const cv = await bart.crossValidate(ref.x, ref.y, {}, { ...options, numTrees, numChains, numThreads, numFolds: 5 });
            expected.check(`${prefix}.y_hat`, cv.predictions);
            expected.check(`${prefix}.folds`, fromOne(cv.folds));
            for (const [error, values] of Object.entries(cv.errors)) expected.check(`${prefix}.${error}`, values);
            if (regression) assert.deepEqual([cv.confusionMatrices, cv.confusionLabels], [null, null]);
            else {
              expected.check(`${prefix}.confusion_matrix`, cv.confusionMatrices[0]);
              assert.deepEqual(cv.confusionLabels, [1, 0]);
            }
            assert.equal(cv.best, 0);
            assert.deepEqual(cv.oosError, cv.errors[regression ? "rmse" : "brier_score"]);
          }
        }
      });

      const cases = {
        cv: {}, cv_more: { ...MORE, cvChainShare: 0.5, ...(regression ? {} : { loss: "log" }) }, random: { search: "random", searchBudget: 6 },
        halving: { search: "halving", searchBudget: 6 }, bayesopt: { search: "bayesopt", searchBudget: 6 },
      };
      for (const [prefix, given] of Object.entries(cases)) {
        test(`fitCv: ${prefix}`, async () => {
          const shares = [];
          const cv = await bart.fitCv(ref.x, ref.y, { ...options, ...grid, ...given, onProgress: (share) => void shares.push(share) });
          assert.ok(shares.length > 0 && shares.every((s, i) => s >= 0 && s <= 1 && (i === 0 || s >= shares[i - 1])));
          for (const key of expected.names(`${prefix}.`)) {
            const what = key.slice(prefix.length + 1);
            if (what === "folds") expected.check(key, fromOne(cv.folds));
            else if (what === "prediction") expected.check(key, await cv.model.predict(first(ref.x, 9)));
            else expected.check(key, what.startsWith("trial_") ? cv.cvTrials[what.slice(6)] : cv.cvStats[what]);
          }
          assert.equal(cv.cvTrials === null, !("search" in given));
          assert.equal(cv.model.numTrees, cv.cvStats.num_trees[0]);
          if (prefix === "cv") { // a model like any other
            const best = { numTrees: cv.cvStats.num_trees[0], k: cv.cvStats.k[0], nu: cv.cvStats.nu[0], q: cv.cvStats.q[0] };
            const again = await bart.fit(ref.x, ref.y, { ...options, ...best });
            assert.ok(Buffer.from(again.toBytes()).equals(Buffer.from(cv.model.toBytes())));
          }
        });
      }

      test("refusals of fitCv, and stopping it", async () => {
        const call = (given) => bart.fitCv(ref.x, ref.y, { ...options, ...given });
        await refused(call({ searchBudget: 3 }), /search_budget/);
        await refused(call({ numFolds: 1 }), /num_folds/);
        await refused(call({ search: "genetic" }), /search must be one of/);
        await refused(call({ loss: "rmse" }), /loss must be one of/);
        await refused(call({ kCvs: [] }), /kCvs is empty/);
        await refused(call({ numTreesCvs: [2.5] }), /whole numbers/);
        await refused(call({ folds: ref.y.map(() => 5) }), /fold must be/);
        await refused(call({ numTrees: 5 }), /numTreesCvs/, TypeError);
        await refused(call({ q: 0.9 }), /nuQCvs/, TypeError);
        await refused(call({ method: "probit" }), /three or more classes/, TypeError);
        await refused(call({ searches: 3 }), /no option searches/, TypeError);
        if (!regression) await refused(call({ nuQCvs: [[3, 0.9]] }), /regression only/);
        await refused(call({ ...grid, onProgress: () => false }), /stopped/, "INTERRUPTED");
        await assert.rejects(call({ ...grid, onProgress: () => { throw new RangeError("of the user"); } }), RangeError);
      });

      test("selectVariablesCv", async () => {
        const model = { ...rest, numTrees };
        delete model.classification;
        const s = await bart.selectVariablesCv(ref.x, ref.y, {
          classification: !regression, model, numFolds: 3, numReplicates: 2, numPermutations: 39, numTrees: 10, numTreesFinal: 10, numThreads: 2, // a chain per thread
        });
        const rules = ["local", "globalMax", "globalSe"], features = Object.keys(s.inclusionProportions);
        expected.check("selection.error_by_method", rules.flatMap((rule) => Array.from(s.errorByMethod[rule])));
        expected.check("selection.best_method", [rules.indexOf(s.bestMethod)]);
        expected.check("selection.important_vars_cv", s.importantVarsCv.map((f) => features.indexOf(f)));
        assert.deepEqual([...s.importantVarsCv].sort(), [...s.selected[s.bestMethod]].sort());
        assert.deepEqual([Math.min(...s.folds), Math.max(...s.folds)], [0, 2]);
      });

      test("the counts of trees, the sparse prior and the scaled weights", async () => {
        const model = await fit();
        expected.check("tree_counts", model.splitCounts({ countTrees: true }));
        for (const [key, countTrees] of [["tree_shares", true], ["split_shares", false]]) {
          const shares = model.inclusionProportions({ countTrees });
          assert.deepEqual(Object.keys(shares), [...model.features]);
          expected.check(key, Object.values(shares));
        }
        expected.check("split_probs", Object.values(model.splitProbabilities()));
        const draws = model.splitConcentrations();
        assert.deepEqual([draws.rows, draws.columns], [model.samplerRecord().numIterations + 1, 2]);
        expected.check("split_concentrations", draws);
        const loaded = bart.fromBytes(model.toBytes());
        assert.deepEqual(loaded.inclusionProportions({ countTrees: true }), model.inclusionProportions({ countTrees: true }));
        const uniform = await bart.fit(ref.x, ref.y, { ...options, numTrees: 5, sparse: false });
        for (const other of [loaded, uniform]) {
          assert.throws(() => other.splitProbabilities(), /no split probabilities/);
          assert.throws(() => other.splitConcentrations(), /no split probabilities/);
        }
        const fresh = first(ref.x, 9), kludge = { regressionKludge: true, yTrain: ref.y };
        if (!regression) return refused(model.projectionWeights(ref.x, fresh, kludge), /regression/);
        const weights = await model.projectionWeights(ref.x, fresh, kludge);
        const wanted = expected.values.scaled_weights;
        expected.compared.add("scaled_weights");
        assert.equal(weights.data.length, wanted.length);
        assert.ok(weights.data.every((w, i) => Math.abs(w - wanted[i]) <= 1e-10 * Math.abs(wanted[i])), "the scaled weights");
        await refused(model.projectionWeights(ref.x, fresh, { regressionKludge: true }), /needs yTrain/);
        await refused(model.projectionWeights(ref.x, fresh, { regressionKludge: true, yTrain: ref.y.slice(1) }), /yTrain/);
      });

      test("messages of a fit", async () => {
        const quiet = await listen(fit);
        assert.deepEqual([quiet.said, quiet.warned], [[], []]);
        const loud = await listen(() => bart.fit(ref.x, ref.y, { ...options, numTrees, verbose: true }));
        assert.deepEqual([loud.said, loud.warned], [TEXTS[`${kind}.fit`], []]);
        assert.ok(Buffer.from(loud.value.toBytes()).equals(Buffer.from(quiet.value.toBytes())));
        const more = { numTrees: 7, dispersedStarts: true, thin: 2, numCuts: 20, ...(regression ? { sigSqEst: 2 } : {}) };
        assert.deepEqual((await listen(() => bart.fit(ref.x, ref.y, { ...options, ...more, verbose: true }))).said, TEXTS[`${kind}.fit_all`]);
        if (!regression) {
          const labels = ref.y.map((v) => (v === 1 ? "sick" : "well"));
          const { said } = await listen(() => bart.fit(ref.x, labels, { ...options, positiveClass: "sick", numTrees: 5, verbose: true }));
          assert.match(said.join("\n"), /"sick" is considered the target level/);
          return;
        }
        const small = { numTrees: 5, numBurnIn: 5, numSamples: 10, numChains: 1, seed: 1, numThreads: 1, verbose: true };
        assert.deepEqual((await listen(() => bart.fit(first(ref.x, 4), ref.y.slice(0, 4), small))).said, TEXTS["few_rows.fit"]);
        const whole = (await listen(() => bart.fit(ref.x, Int32Array.from(ref.y, (_, i) => i), small))).said;
        assert.match(whole.join("\n"), /The response y is integer/);
      });

      test("messages of fitCv", async () => {
        assert.deepEqual((await listen(() => bart.fitCv(ref.x, ref.y, { ...options, ...grid }))).said, []);
        for (const [key, given] of [["cv", {}], ["cv_random", { ...MORE, search: "random", searchBudget: 3 }]]) {
          const { said } = await listen(() => bart.fitCv(ref.x, ref.y, { ...options, ...grid, ...given, verbose: true }));
          const wanted = TEXTS[`${kind}.${key}`];
          assert.deepEqual(said.slice(0, wanted.length), wanted);
          assert.match(said[wanted.length], /^bartMachine initializing with/);
          assert.match(said.at(-1), /^Now building bartMachine for/);
        }
      });

      test("the warning about new data", async () => {
        const model = await fit();
        const fresh = { ...first(ref.x, 3), extra: [1, 2, 3], group: ["violet", "blue", "red"] };
        const calls = [
          (x, o) => model.predict(x, o), (x, o) => model.posterior(x, o), (x, o) => model.credibleIntervals(x, o),
          (x, o) => model.partialDependence(x, "x1", [0.2, 0.4], o), (x, o) => bart.averagePrediction([model], x, o),
        ];
        if (regression) calls.push((x, o) => model.predictionIntervals(x, o));
        else {
          const labelled = bart.fromBytes(model.toBytes(), { classes: [0, 1] });
          calls.push((x, o) => labelled.predictClass(x, o));
        }
        for (const call of calls) {
          assert.deepEqual((await listen(() => call(fresh, {}))).warned, []);
          assert.deepEqual((await listen(() => call(first(ref.x, 3), { verbose: true }))).warned, []);
          const { said, warned } = await listen(() => call(fresh, { verbose: true }));
          assert.equal(warned.length, 1);
          assert.deepEqual([said, lines(warned[0])], [[], TEXTS[`${kind}.new_data`]]);
        }
        // a column that is neither numbers nor strings is ignored too
        const { warned } = await listen(() => model.predict({ ...fresh, extra: [{}, 1, "a"] }, { verbose: true }));
        assert.deepEqual(lines(warned[0]), TEXTS[`${kind}.new_data`]);
      });
    });
  }

  describe(`${name}: the studies of data of no reference`, () => {
    test("the best point of crossValidate", async () => {
      const folds = X.map((_, i) => i % 4), call = { ...SMALL, numFolds: 4, folds };
      const smallest = (values) => values.indexOf(Math.min(...values));
      const cv = await bart.crossValidate(X, Y, { k: [1, 5], numTrees: [1, 10] }, call);
      assert.deepEqual(Array.from(cv.folds), folds);
      assert.equal(cv.best, smallest(cv.errors.rmse));
      const labels = Y.map((v) => (v > 2 ? "yes" : "no"));
      for (const loss of ["brier", "log", "misclassification"]) {
        const c = await bart.crossValidate(X, labels, { k: [1, 5] }, { ...call, loss, probRule: 0.4 });
        assert.equal(c.best, smallest(c.oosError));
        assert.deepEqual(c.confusionLabels, ["yes", "no"]);
        const { counts } = bart.classificationErrors(labels.map((l) => l === "yes"), c.predictions.column(1), { probRule: 0.4 });
        assert.deepEqual(c.confusionMatrices[1].toArrays().slice(0, 2).map((row) => row.slice(0, 2)), counts);
      }
      await refused(bart.crossValidate(X, labels, {}, { ...call, loss: "Brier" }), /loss must be one of/);
      await refused(bart.crossValidate(X, labels, {}, { ...call, probRule: 2 }), /prob_rule/);
    });

    test("selectVariablesCv finds x1, and the warning of too few permutations", async () => {
      const { numTrees, numThreads, ...model } = SMALL;
      const call = { numReplicates: 2, numPermutations: 30, numTrees: 10, numTreesFinal: 10, numFolds: 3, numThreads, model };
      const folds = X.map((_, i) => i % 3);
      const s = await bart.selectVariablesCv(X, Y, { ...call, folds });
      assert.equal(s.importantVarsCv[0], "x1");
      assert.ok(Object.values(s.selected).every((names) => names.includes("x1")));
      assert.deepEqual(Array.from(s.folds), folds);
      await refused(bart.selectVariablesCv(X, Y, { ...call, numFolds: 1 }), /num_folds/);
      await refused(bart.selectVariablesCv(X, Y, { ...call, seed: 1 }), /no option seed here/, TypeError);
      await refused(bart.selectVariablesCv(X, Y, { ...call, onProgress: () => false }), /stopped/, "INTERRUPTED");
      const few = { numReplicates: 2, numPermutations: 10, numTrees: 5, numThreads, model };
      for (const [select, more] of [[bart.selectVariables, {}], [bart.selectVariablesCv, { numFolds: 2, numTreesFinal: 5 }]]) {
        assert.deepEqual((await listen(() => select(X, Y, { ...few, ...more }))).warned, []);
        assert.deepEqual((await listen(() => select(X, Y, { ...few, ...more, verbose: true }))).warned, TEXTS["permutations.10_0.05"]);
      }
      const rare = { ...call, numPermutations: 100, alpha: 0.001, verbose: true };
      assert.deepEqual((await listen(() => bart.selectVariablesCv(X, Y, rare))).warned, TEXTS["permutations.100_0.001"]);
      assert.deepEqual((await listen(() => bart.selectVariablesCv(X, Y, { ...rare, numPermutations: 5, alpha: 0 }))).warned, TEXTS["permutations.5_0"]);
    });

    test("verbose of a hurdle model: nothing when it is fitted, as in R, and the warning about new data", async () => {
      const x = { x1: X.map((row) => row[0]), g: X.map((_, i) => (i % 2 ? "a" : "b")) };
      const y = Y.map((v, i) => (i % 4 === 0 ? 0 : Math.abs(v) + 1));
      const { value: model, said } = await listen(() => bart.fitHurdle(x, y, { ...SMALL, verbose: true }));
      assert.deepEqual(said, []);
      const fresh = { x1: [0.5], g: ["c"], z: ["d"] };
      assert.deepEqual((await listen(() => model.predict(fresh))).warned, []);
      const { warned } = await listen(() => model.predict(fresh, { verbose: true }));
      assert.match(warned[0], /g_c/);
      assert.match(warned[0], /z_d/);
    });
  });

  describe(`${name}: the studies of several classes are R's`, () => {
    const expected = expectedOf("multiclass");
    after(() => {
      if (!process.execArgv.some((a) => a.includes("test-name-pattern"))) expected.all();
    });
    for (const method of METHODS) {
      test(`convergenceDiagnostics of ${method}`, async () => {
        const model = await bart.fitMulticlass(SEVERAL_X, SEVERAL_Y, { method, ...methodOptions(method), ...COMMON, numThreads: THREADS });
        let d;
        for (const numThreads of threaded ? [1, 3] : [1]) {
          d = await model.convergenceDiagnostics(SEVERAL_X, { numRows: 4, numThreads });
          for (const key of expected.names(`convergence_${method}.`)) {
            const what = key.split(".")[1];
            expected.check(key, what === "row" ? d.results.row.map((r) => r + 1) : d.results[what]);
          }
        }
        assert.ok(d instanceof bart.ConvergenceDiagnostics);
        assert.deepEqual(lines(String(d)), TEXTS[`multiclass.convergence_${method}`]);
        assert.equal(d.results.class.length, d.results.rhat.length);
        assert.deepEqual(new Set((await model.convergenceDiagnostics()).results.quantity), new Set([2]));
        await refused(model.convergenceDiagnostics(SEVERAL_X, { rows: [90] }), /between 0 and/);
        await refused(bart.fromBytes(model.toBytes()).convergenceDiagnostics(SEVERAL_X, { numRows: 4 }), /no record/);
      });
    }

    test("fitCv and its messages", async () => {
      const { numTrees, ...options } = COMMON;
      const given = { ...options, numTreesCvs: [5, 10], kCvs: [1, 2], numFolds: 3 };
      for (const numThreads of threaded ? [1, 3] : [1]) {
        const { value: cv, said } = await listen(() => bart.fitCv(SEVERAL_X, SEVERAL_Y, { ...given, numThreads, verbose: true }));
        for (const key of expected.names("cv.")) {
          const what = key.slice(3);
          expected.check(key, what === "folds" ? fromOne(cv.folds) : what === "prediction" ? await cv.model.predict(first(SEVERAL_X, 9)) : cv.cvStats[what]);
        }
        assert.ok(cv.model instanceof bart.MulticlassModel);
        assert.equal(cv.cvTrials, null);
        assert.deepEqual(said, [...TEXTS["multiclass.cv"], ...TEXTS["multiclass.fit"]]);
      }
      await refused(bart.fitCv(SEVERAL_X, SEVERAL_Y, { ...given, search: "random" }), /grid/);
      await refused(bart.fitCv(SEVERAL_X, SEVERAL_Y, { ...given, onProgress: () => false }), /stopped/, "INTERRUPTED");
    });

    test("messages of a fit, and the warning about new data", async () => {
      const small = { numTrees: 5, numBurnIn: 5, numSamples: 10, seed: 7, numChains: 1, numThreads: 1 };
      assert.deepEqual((await listen(() => bart.fit(SEVERAL_X, SEVERAL_Y, small))).said, []);
      const { value: model, said } = await listen(() => bart.fit(SEVERAL_X, SEVERAL_Y, { ...small, verbose: true }));
      assert.deepEqual(said, TEXTS["multiclass.fit"]);
      const fresh = { ...first(SEVERAL_X, 2), more: [1, 2] };
      for (const method of ["predict", "predictClass", "posterior", "credibleIntervals"]) {
        assert.deepEqual((await listen(() => model[method](fresh))).warned, []);
        const { warned } = await listen(() => model[method](fresh, { verbose: true }));
        assert.equal(warned.length, 1);
        assert.match(warned[0], /^    more$/m);
      }
    });
  });
}
