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

const FLAGS = { sampleKCvs: [false, true], sparseCvs: [true, false] };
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
      const grid = { numTreesCvs: [5, 10], kCvs: [2, 3], kFolds: 3, ...(regression ? { nuQCvs: [[3, 0.9], [10, 0.75]] } : {}) };
      const fit = () => bart.bartMachine(ref.x, ref.y, { ...options, numTrees });
      after(() => {
        if (!process.execArgv.some((a) => a.includes("test-name-pattern"))) expected.all();
      });

      test("kFoldCv", async () => {
        for (const [prefix, numChains] of [["k_fold", 2], ["k_fold_one_chain", null]]) {
          // without numChains a classification has a chain per thread, and the reference has two
          for (const numThreads of numChains === null ? [2] : threaded ? [1, 3] : [1]) {
            const cv = await bart.kFoldCv(ref.x, ref.y, {}, { ...options, numTrees, numChains, numThreads, kFolds: 5 });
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

      test("kFoldCv by the log density, and of heteroskedastic models", async () => {
        const call = (given) => bart.kFoldCv(ref.x, ref.y, {}, { ...options, numTrees, kFolds: 5, ...given });
        if (!regression) {
          for (const lossFunction of ["rmse", "log_density"]) await refused(call({ lossFunction }), /for regression/);
          await refused(call({ heteroskedastic: true }), /numeric response/);
          return;
        }
        for (const [prefix, given] of [["k_fold_density", {}], ["k_fold_hetero", { heteroskedastic: true, numVarianceTrees: 5 }],
          ["k_fold_hetero_prior", { heteroskedastic: true, numVarianceTrees: 5, variancePriorSd: 0.5 }]]) {
          const cv = await call({ numChains: 2, lossFunction: "log_density", ...given });
          expected.check(`${prefix}.y_hat`, cv.predictions);
          expected.check(`${prefix}.folds`, fromOne(cv.folds));
          expected.check(`${prefix}.pointwise_log_density`, cv.pointwiseLogDensity);
          assert.deepEqual(Object.keys(cv.errors), ["L1_err", "L2_err", "rmse", "PseudoRsq", "log_density"]);
          for (const [error, values] of Object.entries(cv.errors)) expected.check(`${prefix}.${error}`, values);
          assert.deepEqual(cv.oosError, cv.errors.log_density.map((v) => -v));
        }
        assert.equal((await call({ lossFunction: "rmse" })).pointwiseLogDensity, null);
      });

      const NOISE = { heteroskedasticCvs: [false, true], numVarianceTrees: 5 };
      const noiseCases = {
        cv_density: { lossFunction: "log_density" }, density_bayesopt: { lossFunction: "log_density", search: "bayesopt", searchBudget: 6 },
        cv_hetero: NOISE, hetero_random: { ...NOISE, search: "random", searchBudget: 2, lossFunction: "rmse" },
        cv_all_hetero: { heteroskedastic: true, numVarianceTrees: 5 }, cv_hetero_prior: { ...NOISE, variancePriorSd: 0.5 },
      };
      const cases = {
        cv: {}, cv_more: { ...MORE, cvChainShare: 0.5, ...(regression ? {} : { lossFunction: "log" }) }, random: { search: "random", searchBudget: 6 },
        halving: { search: "halving", searchBudget: 6 }, bayesopt: { search: "bayesopt", searchBudget: 6 },
        cv_flags: FLAGS, flags_random: { ...FLAGS, search: "random", searchBudget: 2 },
        ...(regression ? noiseCases : {}),
      };
      for (const [prefix, given] of Object.entries(cases)) {
        test(`bartMachineCV: ${prefix}`, async () => {
          const shares = [];
          const cv = await bart.bartMachineCV(ref.x, ref.y, { ...options, ...grid, ...given, onProgress: (share) => void shares.push(share) });
          assert.ok(shares.length > 0 && shares.every((s, i) => s >= 0 && s <= 1 && (i === 0 || s >= shares[i - 1])));
          const varies = prefix === "cv_all_hetero" || cv.cvStats.heteroskedastic?.[0] === 1;
          assert.ok(cv.model instanceof (varies ? bart.ExtendedModel : bart.BartMachine));
          for (const key of expected.names(`${prefix}.`)) {
            const what = key.slice(prefix.length + 1);
            if (what === "folds") expected.check(key, fromOne(cv.folds));
            else if (what === "prediction") {
              const prediction = await cv.model.predict(first(ref.x, 9));
              expected.check(key, varies ? prediction.mean : prediction);
            }
            else expected.check(key, what.startsWith("trial_") ? cv.cvTrials[what.slice(6)] : cv.cvStats[what]);
          }
          assert.equal(cv.cvTrials === null, !("search" in given));
          assert.equal((varies ? cv.model.trees() : cv.model).numTrees, cv.cvStats.num_trees[0]);
          if (prefix === "cv") { // a model like any other
            const best = { numTrees: cv.cvStats.num_trees[0], k: cv.cvStats.k[0], nu: cv.cvStats.nu[0], q: cv.cvStats.q[0] };
            const again = await bart.bartMachine(ref.x, ref.y, { ...options, ...best });
            assert.ok(Buffer.from(again.toBytes()).equals(Buffer.from(cv.model.toBytes())));
          }
        });
      }

      test("refusals of bartMachineCV, and stopping it", async () => {
        const call = (given) => bart.bartMachineCV(ref.x, ref.y, { ...options, ...given });
        await refused(call({ searchBudget: 3 }), /search_budget/);
        await refused(call({ kFolds: 1 }), /num_folds/);
        await refused(call({ search: "genetic" }), /search must be one of/);
        await refused(call({ lossFunction: "RMSE" }), /lossFunction must be one of/);
        await refused(call({ lossFunction: "rps" }), /lossFunction must be one of/);
        await refused(call({ heteroskedastic: true, heteroskedasticCvs: [false, true] }), /not both/);
        await refused(call({ heteroskedasticCvs: [0, 1] }), /true or false/);
        await refused(call({ kCvs: [] }), /kCvs is empty/);
        await refused(call({ numTreesCvs: [2.5] }), /whole numbers/);
        await refused(call({ foldsVec: ref.y.map(() => 5) }), /fold must be/);
        await refused(call({ numTrees: 5 }), /numTreesCvs/, TypeError);
        await refused(call({ q: 0.9 }), /nuQCvs/, TypeError);
        await refused(call({ multiclassMethod: "probit" }), /three or more classes/, TypeError);
        await refused(call({ searches: 3 }), /no option searches/, TypeError);
        if (!regression) {
          await refused(call({ nuQCvs: [[3, 0.9]] }), /regression only/);
          for (const given of [{ lossFunction: "rmse" }, { lossFunction: "log_density" }, { heteroskedastic: true }, { heteroskedasticCvs: [false, true] }]) {
            await refused(call(given), /for regression/);
          }
        }
        await refused(call({ ...grid, onProgress: () => false }), /stopped/, "INTERRUPTED");
        await assert.rejects(call({ ...grid, onProgress: () => { throw new RangeError("of the user"); } }), RangeError);
      });

      test("varSelectionByPermute", async () => {
        const model = { ...rest, numTrees, numChains: 5 }; // the models have R's chains all the same
        delete model.classification;
        const s = await bart.varSelectionByPermute(ref.x, ref.y, { classification: !regression, model, numReplicates: 2, numPermutations: 39, numTrees: 10, numThreads: 2 });
        const features = Object.keys(s.inclusionProportions);
        expected.check("select.inclusion", Object.values(s.inclusionProportions));
        expected.check("select.chosen", [s.local, s.globalMax, s.globalSe].flatMap((rule) => features.map((f) => (rule.includes(f) ? 1 : 0))));
        expected.check("select.local_cutoffs", Object.values(s.localCutoffs));
        expected.check("select.global_max_cutoff", [s.globalMaxCutoff]);
        expected.check("select.global_se_cutoffs", Object.values(s.globalSeCutoffs));
      });

      test("varSelectionByPermuteCv", async () => {
        const model = { ...rest, numTrees };
        delete model.classification;
        const s = await bart.varSelectionByPermuteCv(ref.x, ref.y, {
          classification: !regression, model, kFolds: 3, numReplicates: 2, numPermutations: 39, numTrees: 10, numTreesFinal: 10, numThreads: 2, // a chain per thread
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
        expected.check("tree_counts", model.getVarCountsOverChain({ type: "trees" }));
        for (const [key, type] of [["tree_shares", "trees"], ["split_shares", "splits"]]) {
          const shares = model.getVarPropsOverChain({ type });
          assert.deepEqual(Object.keys(shares), [...model.features]);
          assert.throws(() => model.getVarPropsOverChain({ type: "nodes" }), /type must be/);
          expected.check(key, Object.values(shares));
        }
        expected.check("split_probs", Object.values(model.splitProbabilities()));
        const draws = model.splitConcentrations();
        assert.deepEqual([draws.rows, draws.columns], [model.samplerRecord().numIterations + 1, 2]);
        expected.check("split_concentrations", draws);
        const loaded = bart.fromBytes(model.toBytes());
        assert.deepEqual(loaded.getVarPropsOverChain({ type: "trees" }), model.getVarPropsOverChain({ type: "trees" }));
        const uniform = await bart.bartMachine(ref.x, ref.y, { ...options, numTrees: 5, sparse: false });
        for (const other of [loaded, uniform]) {
          assert.throws(() => other.splitProbabilities(), /no split probabilities/);
          assert.throws(() => other.splitConcentrations(), /no split probabilities/);
        }
        const fresh = first(ref.x, 9), kludge = { regressionKludge: true, yTrain: ref.y };
        if (!regression) return refused(model.getProjectionWeights(ref.x, fresh, kludge), /regression/);
        const weights = await model.getProjectionWeights(ref.x, fresh, kludge);
        const wanted = expected.values.scaled_weights;
        expected.compared.add("scaled_weights");
        assert.equal(weights.data.length, wanted.length);
        assert.ok(weights.data.every((w, i) => Math.abs(w - wanted[i]) <= 1e-10 * Math.abs(wanted[i])), "the scaled weights");
        await refused(model.getProjectionWeights(ref.x, fresh, { regressionKludge: true }), /needs yTrain/);
        await refused(model.getProjectionWeights(ref.x, fresh, { regressionKludge: true, yTrain: ref.y.slice(1) }), /yTrain/);
      });

      test("messages of a fit", async () => {
        const quiet = await listen(fit);
        assert.deepEqual([quiet.said, quiet.warned], [[], []]);
        const loud = await listen(() => bart.bartMachine(ref.x, ref.y, { ...options, numTrees, verbose: true }));
        assert.deepEqual([loud.said, loud.warned], [TEXTS[`${kind}.fit`], []]);
        assert.ok(Buffer.from(loud.value.toBytes()).equals(Buffer.from(quiet.value.toBytes())));
        const more = { numTrees: 7, dispersedStarts: true, thin: 2, numCuts: 20, ...(regression ? { sigSqEst: 2 } : {}) };
        assert.deepEqual((await listen(() => bart.bartMachine(ref.x, ref.y, { ...options, ...more, verbose: true }))).said, TEXTS[`${kind}.fit_all`]);
        if (!regression) {
          const labels = ref.y.map((v) => (v === 1 ? "sick" : "well"));
          const { said } = await listen(() => bart.bartMachine(ref.x, labels, { ...options, positiveClass: "sick", numTrees: 5, verbose: true }));
          assert.match(said.join("\n"), /"sick" is considered the target level/);
          return;
        }
        const small = { numTrees: 5, numBurnIn: 5, numSamples: 10, numChains: 1, seed: 1, numThreads: 1, verbose: true };
        assert.deepEqual((await listen(() => bart.bartMachine(first(ref.x, 4), ref.y.slice(0, 4), small))).said, TEXTS["few_rows.fit"]);
        const whole = (await listen(() => bart.bartMachine(ref.x, Int32Array.from(ref.y, (_, i) => i), small))).said;
        assert.match(whole.join("\n"), /The response y is integer/);
      });

      test("messages of bartMachineCV", async () => {
        assert.deepEqual((await listen(() => bart.bartMachineCV(ref.x, ref.y, { ...options, ...grid }))).said, []);
        const noise = [["cv_hetero", NOISE], ["hetero_random", { ...NOISE, numCutsCvs: [null, 20], search: "random", lossFunction: "rmse" }]];
        for (const [key, given] of [["cv", {}], ["cv_random", { ...MORE, search: "random", searchBudget: 3 }], ...(regression ? noise : [])]) {
          const { said } = await listen(() => bart.bartMachineCV(ref.x, ref.y, { ...options, ...grid, ...given, verbose: true }));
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
          (x, o) => model.predict(x, o), (x, o) => model.bartMachineGetPosterior(x, o), (x, o) => model.calcCredibleIntervals(x, o),
          (x, o) => model.pdPlot(x, "x1", [0.2, 0.4], o), (x, o) => bart.predictBartMachineArr([model], x, o),
        ];
        if (regression) calls.push((x, o) => model.calcPredictionIntervals(x, o));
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
    test("the best point of kFoldCv", async () => {
      const folds = X.map((_, i) => i % 4), call = { ...SMALL, kFolds: 4, foldsVec: folds };
      const smallest = (values) => values.indexOf(Math.min(...values));
      const cv = await bart.kFoldCv(X, Y, { k: [1, 5], numTrees: [1, 10] }, call);
      assert.deepEqual(Array.from(cv.folds), folds);
      assert.equal(cv.best, smallest(cv.errors.rmse));
      const labels = Y.map((v) => (v > 2 ? "yes" : "no"));
      for (const loss of ["brier", "log", "misclassification"]) {
        const c = await bart.kFoldCv(X, labels, { k: [1, 5] }, { ...call, lossFunction: loss, probRuleClass: 0.4 });
        assert.equal(c.best, smallest(c.oosError));
        assert.deepEqual(c.confusionLabels, ["yes", "no"]);
        const { counts } = bart.classificationErrors(labels.map((l) => l === "yes"), c.predictions.column(1), { probRuleClass: 0.4 });
        assert.deepEqual(c.confusionMatrices[1].toArrays().slice(0, 2).map((row) => row.slice(0, 2)), counts);
      }
      await refused(bart.kFoldCv(X, labels, {}, { ...call, lossFunction: "Brier" }), /lossFunction must be one of/);
      await refused(bart.kFoldCv(X, labels, {}, { ...call, probRuleClass: 2 }), /prob_rule/);
    });

    test("varSelectionByPermuteCv finds x1, and the warning of too few permutations", async () => {
      const { numTrees, numThreads, ...model } = SMALL;
      const call = { numReplicates: 2, numPermutations: 30, numTrees: 10, numTreesFinal: 10, kFolds: 3, numThreads, model };
      const folds = X.map((_, i) => i % 3);
      const s = await bart.varSelectionByPermuteCv(X, Y, { ...call, foldsVec: folds });
      assert.equal(s.importantVarsCv[0], "x1");
      assert.ok(Object.values(s.selected).every((names) => names.includes("x1")));
      assert.deepEqual(Array.from(s.folds), folds);
      await refused(bart.varSelectionByPermuteCv(X, Y, { ...call, kFolds: 1 }), /num_folds/);
      await refused(bart.varSelectionByPermuteCv(X, Y, { ...call, seed: 1 }), /no option seed here/, TypeError);
      await refused(bart.varSelectionByPermuteCv(X, Y, { ...call, onProgress: () => false }), /stopped/, "INTERRUPTED");
      const few = { numReplicates: 2, numPermutations: 10, numTrees: 5, numThreads, model };
      for (const [select, more] of [[bart.varSelectionByPermute, {}], [bart.varSelectionByPermuteCv, { kFolds: 2, numTreesFinal: 5 }]]) {
        assert.deepEqual((await listen(() => select(X, Y, { ...few, ...more }))).warned, []);
        assert.deepEqual((await listen(() => select(X, Y, { ...few, ...more, verbose: true }))).warned, TEXTS["permutations.10_0.05"]);
      }
      const rare = { ...call, numPermutations: 100, alpha: 0.001, verbose: true };
      assert.deepEqual((await listen(() => bart.varSelectionByPermuteCv(X, Y, rare))).warned, TEXTS["permutations.100_0.001"]);
      assert.deepEqual((await listen(() => bart.varSelectionByPermuteCv(X, Y, { ...rare, numPermutations: 5, alpha: 0 }))).warned, TEXTS["permutations.5_0"]);
    });

    test("verbose of a hurdle model: nothing when it is fitted, as in R, and the warning about new data", async () => {
      const x = { x1: X.map((row) => row[0]), g: X.map((_, i) => (i % 2 ? "a" : "b")) };
      const y = Y.map((v, i) => (i % 4 === 0 ? 0 : Math.abs(v) + 1));
      const { value: model, said } = await listen(() => bart.bartMachineHurdle(x, y, { ...SMALL, verbose: true }));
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
      test(`bartMachineConvergenceDiagnostics of ${method}`, async () => {
        const model = await bart.bartMachineMulticlass(SEVERAL_X, SEVERAL_Y, { multiclassMethod: method, ...methodOptions(method), ...COMMON, numThreads: THREADS });
        let d;
        for (const numThreads of threaded ? [1, 3] : [1]) {
          d = await model.bartMachineConvergenceDiagnostics(SEVERAL_X, { numRows: 4, numThreads });
          for (const key of expected.names(`convergence_${method}.`)) {
            const what = key.split(".")[1];
            expected.check(key, what === "row" ? d.results.row.map((r) => r + 1) : d.results[what]);
          }
        }
        assert.ok(d instanceof bart.ConvergenceDiagnostics);
        assert.deepEqual(lines(String(d)), TEXTS[`multiclass.convergence_${method}`]);
        assert.equal(d.results.class.length, d.results.rhat.length);
        assert.deepEqual(new Set((await model.bartMachineConvergenceDiagnostics()).results.quantity), new Set([2]));
        await refused(model.bartMachineConvergenceDiagnostics(SEVERAL_X, { rows: [90] }), /between 0 and/);
        await refused(bart.fromBytes(model.toBytes()).bartMachineConvergenceDiagnostics(SEVERAL_X, { numRows: 4 }), /no record/);
      });
    }

    test("bartMachineCV and its messages", async () => {
      const { numTrees, ...options } = COMMON;
      const given = { ...options, numTreesCvs: [5, 10], kCvs: [1, 2], kFolds: 3 };
      for (const numThreads of threaded ? [1, 3] : [1]) {
        const { value: cv, said } = await listen(() => bart.bartMachineCV(SEVERAL_X, SEVERAL_Y, { ...given, numThreads, verbose: true }));
        for (const key of expected.names("cv.")) {
          const what = key.slice(3);
          expected.check(key, what === "folds" ? fromOne(cv.folds) : what === "prediction" ? await cv.model.predict(first(SEVERAL_X, 9)) : cv.cvStats[what]);
        }
        assert.ok(cv.model instanceof bart.MulticlassModel);
        assert.equal(cv.cvTrials, null);
        assert.deepEqual(said, [...TEXTS["multiclass.cv"], ...TEXTS["multiclass.fit"]]);
      }
      await refused(bart.bartMachineCV(SEVERAL_X, SEVERAL_Y, { ...given, search: "random" }), /grid/);
      await refused(bart.bartMachineCV(SEVERAL_X, SEVERAL_Y, { ...given, onProgress: () => false }), /stopped/, "INTERRUPTED");
    });

    test("messages of a fit, and the warning about new data", async () => {
      const small = { numTrees: 5, numBurnIn: 5, numSamples: 10, seed: 7, numChains: 1, numThreads: 1 };
      assert.deepEqual((await listen(() => bart.bartMachine(SEVERAL_X, SEVERAL_Y, small))).said, []);
      const { value: model, said } = await listen(() => bart.bartMachine(SEVERAL_X, SEVERAL_Y, { ...small, verbose: true }));
      assert.deepEqual(said, TEXTS["multiclass.fit"]);
      const fresh = { ...first(SEVERAL_X, 2), more: [1, 2] };
      for (const method of ["predict", "predictClass", "bartMachineGetPosterior", "calcCredibleIntervals"]) {
        assert.deepEqual((await listen(() => model[method](fresh))).warned, []);
        const { warned } = await listen(() => model[method](fresh, { verbose: true }));
        assert.equal(warned.length, 1);
        assert.match(warned[0], /^    more$/m);
      }
    });
  });
}
