// What is done with many ordinal models, and their partial dependence, against what R gives (bindings/reference/ordinal, make_ordinal_reference.R): every number exactly.
// For the addon and for WebAssembly: ordinalSuite(name, api)
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE } from "./helper.js";
import { same, valuesFile } from "./diagnostics.js";
import { listen, refused } from "./studies.js";

const FOLDER = join(REFERENCE, "ordinal");
const TEXTS = {};
{
  let name = null;
  for (const line of readFileSync(join(FOLDER, "messages.txt"), "utf8").replace(/\n$/, "").split("\n")) {
    if (line.startsWith("== ")) TEXTS[(name = line.slice(3))] = [];
    else TEXTS[name].push(line);
  }
}
const [HEADER, ...ROWS] = readFileSync(join(REFERENCE, "wrappers", "data.csv"), "utf8").trim().split("\n").map((line) => line.split(",").map((v) => v.replaceAll('"', "")));
const column = (name) => ROWS.map((row) => row[HEADER.indexOf(name)]);
const X = { x1: column("x1").map(Number), x2: column("x2").map(Number), g: column("g") };
const NINE = Object.fromEntries(Object.entries(X).map(([name, values]) => [name, values.slice(0, 9)]));
const LEVELS = ["low", "mid", "high"];
const Y = column("y").map((v) => (v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high"));
const SMALL = { numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7, levels: LEVELS, numThreads: 2 };
const CASES = { plain: {}, mixed: { linearCovariates: "x2", randomIntercepts: "g" }, cloglog: { ordinalLink: "cloglog" } };
const MORE = { alphaCvs: [0.95, 0.5], numCutsCvs: [null, 20] };

export function ordinalSuite(name, bart) {
  for (const [kind, own] of Object.entries(CASES)) {
    describe(`${name}: the functions of ordinal models (${kind}) are R's`, () => {
      const want = valuesFile(join(FOLDER, `${kind}.txt`));
      const check = (what, values) => same(values?.data ?? values, want[what], what);
      const given = { ...SMALL, ...own };

      test("cross-validation", async () => {
        for (const numThreads of [1, 2]) {
          const r = await bart.kFoldCv(X, Y, {}, { ...given, numThreads, numTrees: 10, kFolds: 3 });
          check("k_fold.phat", r.predictions);
          check("k_fold.folds", Array.from(r.folds, (f) => f + 1));
          check("k_fold.confusion_matrix", r.confusionMatrices[0]);
          for (const what of ["misclassification_error", "ranked_probability_score", "brier_score", "log_loss"]) check(`k_fold.${what}`, r.errors[what]);
          assert.deepEqual([r.best, r.confusionLabels, r.predictions.dims], [0, LEVELS, [Y.length, 3, 1]]);
          assert.deepEqual(r.oosError, r.errors.ranked_probability_score);
        }
        const r = await bart.kFoldCv(X, Y, { numTrees: [5, 10] }, { ...given, kFolds: 3, lossFunction: "log" });
        check("k_fold.phat", r.predictions.data.slice(3 * Y.length));
        assert.deepEqual(r.oosError, r.errors.log_loss);
      });

      test("the search for hyperparameters", async () => {
        const grid = { numTreesCvs: [5, 10], kFolds: 3, ...(kind === "cloglog" ? {} : { kCvs: [1, 2] }) };
        const flags = { sparseCvs: [true, false], ...(kind === "cloglog" ? {} : { sampleKCvs: [false, true] }) };
        const cases = { cv: {}, cv_more: { ...MORE, cvChainShare: 0.5, lossFunction: "log" }, cv_flags: flags };
        for (const search of ["random", "halving", "bayesopt"]) cases[search] = { search, searchBudget: 4 };
        for (const [what, options] of Object.entries(cases)) {
          const r = await bart.bartMachineCV(X, Y, { ...given, ...grid, ...options });
          assert.ok(r.model instanceof bart.ExtendedModel && r.model.ordinal);
          check(`${what}.prediction`, (await r.model.predict(NINE, { numThreads: 2 })).class_probs);
          check(`${what}.folds`, Array.from(r.folds, (f) => f + 1));
          for (const [name, values] of Object.entries(r.cvStats)) if (`${what}.${name}` in want) check(`${what}.${name}`, values);
          for (const [name, values] of Object.entries(r.cvTrials ?? {})) if (`${what}.trial_${name}` in want) check(`${what}.trial_${name}`, values);
          assert.equal(r.cvTrials === null, what.startsWith("cv"));
        }
        for (const [what, options] of Object.entries({ cv: {}, cv_random: { ...MORE, search: "random", searchBudget: 3 }, cv_flags: flags })) {
          const { said } = await listen(() => bart.bartMachineCV(X, Y, { ...given, ...grid, ...options, verbose: true }));
          assert.deepEqual(said.filter((line) => line.startsWith("  bartMachine CV")), TEXTS[`${kind}.${what}`]);
        }
      });

      test("the covariate test", async () => {
        const tests = { x1: ["x1", 5], all: [null, 5], stop: [kind === "mixed" ? "x1" : ["x1", "x2"], 19, 0.15], ...(kind === "mixed" ? { linear: ["x2", 5], groups: ["g", 5] } : {}) };
        for (const [what, [covariates, numPermutations, stopAlpha = null]] of Object.entries(tests)) {
          for (const numThreads of [1, 2]) {
            const t = await bart.covImportanceTest(X, Y, { ...given, numThreads, numTrees: 10, covariates, numPermutations, stopAlpha });
            check(`test_${what}.fit`, [t.fit]);
            check(`test_${what}.permuted_fits`, t.permutedFits);
            check(`test_${what}.p_value`, [t.pValue]);
            assert.match(t.figure().description[0].panels[0].title, /Null Samples of Ranked Probability Scores/);
          }
        }
      });

      test("partial dependence", async () => {
        const model = await bart.bartMachineOrdinal(X, Y, LEVELS, { ...given, levels: undefined, numTrees: 10 });
        for (const [what, j] of Object.entries({ pd: "x1", ...(kind === "mixed" ? { pd_linear: "x2" } : {}) })) {
          const pd = await model.pdPlot(X, j, want[`${what}.values`], { numThreads: 2 });
          check(`${what}.averages`, pd.averages);
          check(`${what}.latent`, pd.latent);
          assert.deepEqual(pd.averages.dims, [3, 100, 3]);
          assert.deepEqual(pd.figure.description[0].panels.map((panel) => panel.title), LEVELS);
        }
        await refused(model.pdPlot(X, "g", [0.5]), /g/);
      });

      test("importance, interactions and selection", async () => {
        const importance = await bart.investigateVarImportance(X, Y, { ...given, numReplicates: 3, numTrees: 5 });
        assert.deepEqual(Array.from(importance.features), kind === "mixed" ? ["x1"] : ["x1", "x2", "g_a", "g_b", "g_c"]);
        check("inclusion", importance.proportions);
        check("inclusion_trees", (await bart.investigateVarImportance(X, Y, { ...given, numReplicates: 3, numTrees: 5, type: "trees" })).proportions);
        const pairs = await bart.interactionInvestigator(X, Y, { ...given, numReplicates: 3, numTrees: 5 });
        check("interactions.mean", pairs.mean);
        check("interactions.sd", pairs.sd);
        const { numThreads, ...model } = given;
        const options = { numThreads, numPermutations: 19, numReplicates: 2, numTrees: 5, model: { ...model, numTrees: 10 } };
        const s = await bart.varSelectionByPermute(X, Y, options);
        check("select.inclusion", Object.values(s.inclusionProportions));
        const features = Object.keys(s.inclusionProportions);
        check("select.chosen", [s.local, s.globalMax, s.globalSe].flatMap((rule) => features.map((f) => (rule.includes(f) ? 1 : 0))));
        assert.ok(s.figure().description.length > 0);
        const cv = await bart.varSelectionByPermuteCv(X, Y, { ...options, kFolds: 3, numTreesFinal: 10 });
        check("selection.error_by_method", ["local", "globalMax", "globalSe"].flatMap((rule) => Array.from(cv.errorByMethod[rule])));
        check("selection.best_method", [["local", "globalMax", "globalSe"].indexOf(cv.bestMethod)]);
        check("selection.important_vars_cv", cv.importantVarsCv.map((f) => features.indexOf(f)));
      });
    });
  }

  test(`${name}: what the functions of ordinal models refuse`, async () => {
    const options = { ...SMALL, numTrees: 5 };
    const two = Y.map((v) => v === "low");
    await refused(bart.kFoldCv(X, two, {}, { ...options, levels: undefined, ordinalLink: "cloglog" }), /levels/, TypeError);
    await refused(bart.kFoldCv(X, Y, {}, { ...options, classification: true }), /ordinal/);
    await refused(bart.kFoldCv(X, Y, { nu: [3] }, options), /nu and q/);
    await refused(bart.kFoldCv(X, two, {}, { ...options, levels: undefined, lossFunction: "rps" }), /lossFunction/);
    await refused(bart.bartMachineCV(X, Y, { ...SMALL, ordinalLink: "cloglog", kCvs: [1, 2] }), /k has no effect/);
    const other = await bart.bartMachineExtended(X, column("y").map(Number), { linearCovariates: "x2", numTrees: 5, numBurnIn: 5, numSamples: 10, seed: 1 });
    await refused(other.pdPlot(X, "x1", [0.5]), /ordinal/);
  });
}
