// The checks of the assumptions about the noise, the numbers of R's summary(), tidy(), glance() and augment(), and the messages of the extended models, against what R
// gives (bindings/reference/checks, make_checks_reference.R): exactly, but R's own shapiro.test() and t.test() to 1e-9. For the addon and for WebAssembly
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE, reference } from "./helper.js";
import { same, valuesFile } from "./diagnostics.js";
import { N, OF, OPTIONS, X, models } from "./extended.js";
import { COMMON, METHODS, X as SEVERAL_X, Y as SEVERAL_Y, methodOptions } from "./multiclass.js";
import { listen, refused } from "./studies.js";

const FOLDER = join(REFERENCE, "checks");
const NUMBERS = Object.fromEntries(["regression", "classification", "multiclass", "extended", "causal"].map((kind) => [kind, valuesFile(join(FOLDER, `${kind}.txt`))]));
const TEXTS = {};
{
  let name = null;
  for (const line of readFileSync(join(FOLDER, "messages.txt"), "utf8").trimEnd().split("\n")) {
    if (line.startsWith("== ")) TEXTS[(name = line.slice(3))] = [];
    else TEXTS[name].push(line);
  }
}
const TESTS = ["breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i", "bart_coordinates", "shapiro_wilk",
  "t_test_mean_zero"];
const near = (actual, expected, what) => {
  const values = Array.from(actual);
  assert.ok(values.length === expected.length && values.every((v, i) => Math.abs(v - expected[i]) <= 1e-9 * Math.abs(expected[i])), `${what}: ${values} is not ${expected}`);
};

function sameCheck(name, check) {
  const want = NUMBERS.regression;
  same(check.table.map((row) => TESTS.indexOf(row.test)), want[`${name}.test`], name);
  for (const column of ["statistic", "df", "p_value", "n"]) {
    const expected = want[`${name}.${column}`];
    assert.equal(check.table.every((row) => column in row), expected !== undefined, `${name}.${column}`);
    if (expected) (name === "normality" ? near : same)(check.table.map((row) => row[column]), expected, `${name}.${column}`);
  }
  same(check.residuals, want[`${name}.residuals`], name);
}

// Every number of the reference is there, and nothing else but what is no number of R's list
function sameList(kind, name, list) {
  const want = Object.entries(NUMBERS[kind]).filter(([key]) => key.startsWith(`${name}.`)).map(([key, values]) => [key.slice(name.length + 1), values]);
  assert.ok(want.length > 0);
  const others = ["version", "pred_type", "rhat_of", "time_to_build", "num_cores", "multiclass_method", "classes", ...want.map(([key]) => key)];
  assert.deepEqual(Object.keys(list).filter((key) => !others.includes(key)), []);
  for (const [key, values] of want) {
    const actual = typeof list[key] === "object" ? list[key] : [Number(list[key])];
    (["normality_p_val", "zero_mean_p_val"].includes(key) ? near : same)(actual, values, `${name}.${key}`);
  }
}

export function checksSuite(name, bart) {
  describe(`${name}: the checks of the noise, summaryValues, tidy and glance are R's`, () => {
    test("the checks", async () => {
      const ref = reference("regression"), want = NUMBERS.regression;
      const model = await bart.bartMachine(ref.x, ref.y, { ...ref.options, numThreads: 2 });
      const small = { numPermutations: 19, numTrees: 5, seed: 3 };
      const check = await model.checkAssumptionHomoskedasticity(ref.x, small);
      sameCheck("homoskedasticity", check);
      check.fitted.forEach((v, i) => assert.ok(Math.abs(ref.y[i] - v - check.residuals[i]) < 1e-12));
      sameCheck("homoskedasticity_folds", await model.checkAssumptionHomoskedasticity(ref.x, { ...small, residuals: "out_of_fold", kFolds: 4 }));
      const [white, ...none] = (await model.checkAssumptionHomoskedasticity(ref.x, { ...small, tests: "white" })).table;
      assert.deepEqual([white.test, white.p_value, none], ["white", want["homoskedasticity.p_value"][1], []]);
      const structures = { order: want.order, groups: ref.x.group, coordinates: ref.x.x1.map((v, i) => [v, ref.x.x2[i]]) };
      const few = { numPermutations: 99, bartPermutations: 19, numTrees: 5, seed: 4 };
      const all = await model.checkAssumptionIndependence({ ...structures, ...few });
      sameCheck("independence", all);
      assert.deepEqual(all.table.map((row) => row.structure), ["order", "order", "order", "groups", "groups", "coordinates", "coordinates"]);
      sameCheck("independence_some", await model.checkAssumptionIndependence({ ...structures, ...few, tests: ["morans_i", "ljung_box"], maxLag: 3, kNeighbors: 4 }));
      sameCheck("normality", model.checkAssumptionErrorNormality());

      await refused(model.checkAssumptionHomoskedasticity(ref.x, { tests: ["nothing"] }), /tests must be one of/);
      await refused(model.checkAssumptionHomoskedasticity(ref.x, { residuals: "out_of_fold", kFolds: 1 }), /kFolds/);
      await refused(model.checkAssumptionHomoskedasticity(ref.x, { folds: 3 }), /no option folds/, TypeError);
      await refused(model.checkAssumptionIndependence(), /structure/);
      await refused(model.checkAssumptionIndependence({ order: [1, 2] }), /order/);
      await refused(model.checkAssumptionIndependence({ groups: [null, ...ref.x.group.slice(1)] }), /missing/);
      await refused(model.checkAssumptionHomoskedasticity(ref.x, { onProgress: () => false, numPermutations: 5000 }), /./, "INTERRUPTED");
      const loaded = bart.fromBytes(model.toBytes());
      await refused(loaded.checkAssumptionHomoskedasticity(ref.x), /loaded model/);
      assert.throws(() => loaded.checkAssumptionErrorNormality(), /loaded model/);

      // the plots of R's functions
      const variance = (o = {}) => model.checkAssumptionHomoskedasticity(ref.x, { tests: "white", seed: 1, ...o });
      const calls = [[null, (o) => model.checkAssumptionErrorNormality(o)], ["Fitted Values", variance], ["Actual Values", (o) => variance({ heteroPlot: "ys", ...o })]];
      for (const [label, call] of calls) {
        const drawn = await call(), without = await call({ plot: false });
        const [panel, ...others] = drawn.figure.description[0].panels;
        assert.equal(others.length, 0);
        assert.equal(panel.title.includes("Assessment of Heteroskedasticity"), label !== null);
        if (label) assert.equal(panel.x_label, label);
        assert.equal(without.figure, null);
        assert.deepEqual([without.table, without.residuals], [drawn.table, drawn.residuals]);
      }
      // they are of the residuals that were tested, out of fold against the out-of-fold fitted values
      const points = (c) => c.figure.description[0].panels[0].layers.filter((layer) => layer.y).sort((a, b) => b.y.length - a.y.length)[0];
      const inside = await variance(), folds = await variance({ residuals: "out_of_fold", kFolds: 3 });
      assert.notDeepEqual(folds.residuals, inside.residuals);
      for (const check of [inside, folds]) {
        same(points(check).y, Array.from(check.residuals), "the residuals that were tested");
        same(points(check).x, Array.from(check.fitted), "their fitted values");
        near(check.fitted.map((v, i) => v + check.residuals[i]), ref.y, "y");
      }
      const againstY = await variance({ residuals: "out_of_fold", kFolds: 3, heteroPlot: "ys" });
      same(points(againstY).y, Array.from(folds.residuals), "the residuals that were tested, against y");
      near(points(againstY).x, ref.y, "y");
      assert.equal(all.figure, undefined);
      await refused(variance({ heteroPlot: "x" }), /heteroPlot/);
      const gaps = reference("classification").x;
      const other = await bart.bartMachine(gaps, want.y_missing, {
        numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 12, useMissingData: true, missingIndicators: true, numThreads: 2,
      });
      sameCheck("homoskedasticity_missing", await other.checkAssumptionHomoskedasticity(gaps, small));
    });

    test("the old names are gone", () => {
      const functions = ["fit", "fitMulticlass", "fitExtended", "fitOrdinal", "fitCv", "fitArray", "fitCausal", "fitSurvival", "fitCompetingRisks", "fitRecurrent", "fitHurdle", "fitBcf", "load",
        "averagePrediction", "crossValidate", "selectVariables", "selectVariablesCv", "permutationTest", "varImportance", "interactions", "modelMatrix", "buildInfo"];
      const methods = ["checkHomoskedasticity", "checkIndependence", "checkErrorNormality", "load", "save", "posterior", "credibleIntervals", "predictionIntervals", "partialDependence",
        "sigsqs", "splitCounts", "inclusionProportions", "linearPart", "cutpoints", "aftSurvival", "nodeTable", "sameLeaf", "projectionWeights", "convergenceDiagnostics", "hazardRatio",
        "summaryText", "varImportance"];
      assert.deepEqual(functions.filter((old) => old in bart || old in bart.default), []);
      for (const kind of ["BartMachine", "MulticlassModel", "ExtendedModel", "BcfModel", "WrapperModel", "CausalModel", "SurvivalModel", "RecurrentModel", "HurdleModel"]) {
        assert.deepEqual(methods.filter((old) => old in bart[kind].prototype || old in bart[kind]), [], kind);
      }
      assert.ok(!("predict" in bart.BcfModel.prototype));
      assert.deepEqual(["errorAssumptions", "convergenceDiagnostics", "yVsYhat", "partialDependence"].filter((old) => old in bart.plots), []);
    });

    for (const kind of ["regression", "classification"]) {
      test(`summaryValues, tidy and glance: ${kind}`, async () => {
        const ref = reference(kind);
        const model = await bart.bartMachine(ref.x, ref.y, { ...ref.options, numThreads: 2 }), loaded = bart.fromBytes(model.toBytes());
        sameList(kind, "summary", model.summaryValues());
        sameList(kind, "summary_loaded", loaded.summaryValues());
        assert.deepEqual([model.summaryValues().pred_type, model.summaryValues().version], [kind, bart.engineVersion()]);
        for (const [key, type] of [["tidy", "splits"], ["tidy_trees", "trees"]]) {
          const rows = model.tidy({ type });
          same(rows.map((row) => model.features.indexOf(row.term)), NUMBERS[kind][`${key}.term`], key);
          for (const column of ["inclusion_proportion", "count"]) same(rows.map((row) => row[column]), NUMBERS[kind][`${key}.${column}`], column);
        }
        sameList(kind, "glance", model.glance());
        assert.ok(Number.isNaN(loaded.glance().nobs));
        assert.throws(() => model.tidy({ type: "nodes" }), /type/);
        if (kind === "classification") assert.throws(() => model.checkAssumptionErrorNormality(), /regression/);
      });
    }

    for (const kind of ["mixed", "mixed_class", "censored", "ordinal", "heteroskedastic"]) {
      test(`summaryValues and messages: ${kind}`, async () => {
        const { value: model, said } = await listen(() => models(bart)[kind][1]({ ...OPTIONS, numThreads: 2, verbose: true }));
        assert.deepEqual(said, TEXTS[kind]);
        const quiet = await listen(() => models(bart)[kind][1]({ ...OPTIONS, numThreads: 2 }));
        assert.deepEqual([quiet.said, quiet.warned], [[], []]); // nothing without verbose
        sameList("extended", `summary_${kind}`, model.summaryValues());
        if (["mixed", "censored", "heteroskedastic"].includes(kind)) { // as in R, of the residuals of the whole model
          const check = model.checkAssumptionErrorNormality(), want = NUMBERS.extended;
          for (const column of ["statistic", "p_value", "n"]) near(check.table.map((row) => row[column]), want[`normality_${kind}.${column}`], column);
          near(check.residuals, want[`normality_${kind}.residuals`], "residuals");
          await refused(Promise.resolve().then(() => model.trees().checkAssumptionIndependence({ order: X.x1 })), /linear part/);
        } else assert.throws(() => model.checkAssumptionErrorNormality(), /regression/);
        assert.deepEqual([model.glance().nobs, Number.isNaN(model.glance().rhat)], [N, kind === "ordinal"]);
        assert.deepEqual(model.tidy(), model.trees().tidy());
      });
    }

    // The held-out errors of data given as test data, in the list and in the text
    function sameErrors(kind, key, model, x, y) {
      const test = { newData: x, newY: Array.from(y).reverse() };
      const list = model.summaryValues(test), errors = Object.fromEntries(Object.entries(list).filter(([name]) => name.startsWith("held_out")));
      sameList(kind, key, errors);
      assert.deepEqual(Object.keys(list).filter((name) => !(name in errors)), [...Object.keys(model.summaryValues()), ...(key === "errors_of_log" ? ["unreliable_means"] : [])]);
      const text = model.summary(test);
      assert.ok(text.includes(`held-out statistics (n = ${y.length}`) && !text.includes("held-out error:") && model.summary().includes("held-out error:"));
      return text;
    }
    for (const kind of ["regression", "classification"]) {
      test(`held-out errors: ${kind}`, async () => {
        const ref = reference(kind), model = await bart.bartMachine(ref.x, ref.y, { ...ref.options, numThreads: 2 });
        const lines = (text) => text.split("\n").filter((line) => !line.startsWith("built in"));
        assert.deepEqual(lines(sameErrors(kind, "errors", model, ref.x, ref.y)), lines(readFileSync(join(REFERENCE, kind, "summary_held_out.txt"), "utf8")));
        assert.equal(model.summaryValues().rhat_of, "f(x)");
        assert.throws(() => model.summary({ newData: ref.x }), /both newData and newY/);
        assert.throws(() => model.summary({ newData: ref.x, newY: Array.from(ref.y).slice(1) }), /one value for every row/);
      });
    }
    for (const kind of ["mixed", "mixed_class", "ordinal", "heteroskedastic", "of_log"]) {
      test(`held-out errors: ${kind}`, async () => {
        const y = { mixed_class: OF.event, ordinal: OF.y.map((v) => (v <= 0.8 ? 0 : v <= 1.6 ? 1 : 2)), of_log: OF.time }[kind] ?? OF.y;
        const model = await models(bart)[kind][1]({ ...OPTIONS, numThreads: 2 });
        const text = sameErrors("extended", `errors_${kind}`, model, X, kind === "ordinal" ? Array.from(y, (k) => ["low", "mid", "high"][k]) : y);
        assert.equal(text.includes("on the scale of y"), kind === "of_log");
      });
    }
    test("a censored model has no held-out error", async () => {
      const model = await models(bart).censored[1]({ ...OPTIONS, numThreads: 2 });
      assert.ok(!model.summary().includes("held-out error:"));
      assert.throws(() => model.summary({ newData: X, newY: OF.y }), /censored/);
    });

    test("messages of the extended models with more options", async () => {
      for (const kind of ["interval", "ordinal_cloglog"]) {
        assert.deepEqual((await listen(() => models(bart)[kind][1]({ ...OPTIONS, numThreads: 2, verbose: true }))).said, TEXTS[kind]);
      }
      const options = {
        ...OPTIONS, numTrees: 7, randomIntercepts: "g", dispersedStarts: true, thin: 2, numCuts: 20, sigSqEst: 2, useMissingData: true, missingIndicators: true, verbose: true,
      };
      assert.deepEqual((await listen(() => bart.bartMachineExtended(X, Int32Array.from(OF.event), options))).said, TEXTS.mixed_options);
    });

    test("the plot of y against the fit of an extended model", async () => {
      const model = await models(bart).heteroskedastic[1]({ ...OPTIONS, numThreads: 2 });
      const r = await model.predict(X, { confLevel: 0.9 });
      const plain = {}; // a plain regression's figure from the same numbers
      for (const [intervals, lower, upper] of [["none", [], []], ["credible", r.lower, r.upper], ["prediction", r.prediction_lower, r.prediction_upper]]) {
        plain.predict = async () => r.mean;
        plain.calcCredibleIntervals = plain.calcPredictionIntervals = async () => new bart.Matrix(Float64Array.of(...lower, ...upper), N, 2);
        plain.classification = false;
        const [want, got] = await Promise.all([plain, model].map((m) => bart.plots.plotYVsYhat(m, X, OF.y, { intervals, confLevel: 0.9 })));
        assert.deepEqual(got.description, want.description);
      }
      await refused(bart.plots.plotYVsYhat(await models(bart).ordinal[1]({ ...OPTIONS, numThreads: 2 }), X, OF.y), /regression/);
    });

    test("tidy and augment of a causal forest", async () => {
      const want = valuesFile(join(REFERENCE, "extended", "bcf.txt"));
      const model = await bart.bartMachineBcf(X, OF.treatment, OF.y, { ...OPTIONS, numEffectTrees: 5, numThreads: 2 });
      for (const rows of [model.tidy(), model.tidy({ confLevel: 0.95 })]) {
        same(["estimate", "std.error", "conf.low", "conf.high"].flatMap((column) => rows.map((row) => row[column])), want["causal.estimates"], "tidy");
        same(rows.map((row) => row.n), want["causal.num_averaged"], "n");
      }
      assert.ok(model.tidy({ confLevel: 0.5 })[0]["conf.low"] > model.tidy()[0]["conf.low"]);
      const r = model.fitResults();
      model.augment(X, OF.treatment).forEach((row, i) => {
        assert.deepEqual([row[".cate"], row[".fitted"], row[".flagged"]], [r.cate_mean[i], (OF.treatment[i] === 1 ? r.mu_1 : r.mu_0)[i], r.flagged[i] === 1]);
      });
      const loaded = bart.fromBytes(model.toBytes());
      assert.throws(() => loaded.tidy(), /loaded/);
      assert.throws(() => loaded.augment(X, OF.treatment), /loaded/);
      // with units flagged and left out of the averages, where the ATE is not the mean effect over all units
      const some = await bart.bartMachineBcf(X, OF.treatment, OF.y, {
        ...OPTIONS, propensity: Array.from(X.x1, (v) => 0.3 + 0.4 * v), numEffectTrees: 5, excludeFlagged: true, overlapCut: 0.1, numThreads: 2,
      });
      same(some.summaryValues().num_flagged, NUMBERS.causal["forest.num_flagged"], "num_flagged");
      for (const [key, rows] of [["forest", some.tidy()], ["forest", some.tidy({ confLevel: 0.95 })], ["forest_80", some.tidy({ confLevel: 0.8 })]]) {
        for (const column of ["estimate", "std.error", "conf.low", "conf.high", "n"]) same(rows.map((row) => row[column]), NUMBERS.causal[`${key}.${column}`], column);
      }
    });

    for (const method of METHODS) {
      test(`importance, partial dependence and the permutation test: ${method}`, async () => {
        const want = NUMBERS.multiclass, options = { ...COMMON, multiclassMethod: method, ...methodOptions(method), numThreads: 2 };
        const model = await bart.bartMachineMulticlass(SEVERAL_X, SEVERAL_Y, options);
        const forests = { sequential: ["lo vs later", "mid vs later"], probit_independent: ["hi", "lo", "mid"], probit: ["hi", "mid"] }[method];
        for (const m of [model, bart.fromBytes(model.toBytes())]) {
          for (const [key, type] of [["importance", "splits"], ["importance_trees", "trees"]]) {
            const got = m.investigateVarImportance({ type });
            const order = got.features.map((_, j) => j).sort((a, b) => got.mean[got.features[b]] - got.mean[got.features[a]]);
            assert.deepEqual([got.forests, got.features], [forests, [...model.features]]);
            same(order, want[`${key}_${method}.term`], key);
            same(order.map((j) => got.mean[got.features[j]]), want[`${key}_${method}.mean`], key);
            same(order.flatMap((j) => Array.from(got.byForest.column(j))), want[`${key}_${method}.by_forest`], key);
          }
        }
        assert.match(model.investigateVarImportance().figure({ numVarPlot: 2 }).description[0].panels[0].y_label, /average over the forests/);
        const values = want[`pd_${method}.values`];
        const { averages: draws, figure: none } = await model.pdPlot(SEVERAL_X, "x1", values, { plot: false, numThreads: 1 });
        assert.equal(none, null);
        assert.deepEqual(draws.dims, [3, model.numSamples, 3]);
        same(draws.data, want[`pd_${method}.draws`], "partial dependence");
        const { figure, values: given } = await model.pdPlot(SEVERAL_X, 0, values, { confLevel: 0.9 });
        same(given, values, "values");
        assert.deepEqual(figure.description[0].panels.map((panel) => panel.title), model.classes);
        await refused(model.pdPlot(SEVERAL_X, "nope", values), /feature/);
        for (const [key, covariates, title] of [["test_g", "g", "covariate(s): g (multiclass)"], ["test_all", null, "omnibus test for covariate importance (multiclass)"]]) {
          for (const numThreads of [1, 2]) {
            const t = await bart.covImportanceTest(SEVERAL_X, SEVERAL_Y, { ...options, covariates, numPermutations: 7, numThreads });
            same([t.fit], want[`${key}_${method}.fit`], key);
            same(t.permutedFits, want[`${key}_${method}.permuted_fits`], key);
            same([t.pValue], want[`${key}_${method}.p_value`], key);
            assert.ok(t.figure().description[0].panels[0].title.includes(title));
          }
        }
        await refused(bart.covImportanceTest(SEVERAL_X, SEVERAL_Y, { ...options, covariates: "g", stopAlpha: 0.1 }), /stopAlpha/);
      });
    }

    test("summaryValues of the multiclass models", async () => {
      for (const method of METHODS) {
        const model = await bart.bartMachineMulticlass(SEVERAL_X, SEVERAL_Y, { ...COMMON, multiclassMethod: method, ...methodOptions(method), numThreads: 2 }), list = model.summaryValues();
        sameErrors("multiclass", `errors_${method}`, model, SEVERAL_X, SEVERAL_Y);
        sameList("multiclass", `summary_${method}`, list);
        assert.deepEqual([list.multiclass_method, list.classes], [method, ["hi", "lo", "mid"]]);
      }
    });

    test("tidy and augment of a causal model, the message of a causal forest, bartMachineBuildInfo", async () => {
      const model = await bart.fromBytes(new Uint8Array(readFileSync(join(REFERENCE, "wrappers", "causal.bart"))));
      for (const [key, options] of [["tidy", {}], ["tidy_80", { confLevel: 0.8 }]]) {
        const rows = model.tidy(options);
        assert.deepEqual(rows.map((row) => row.term), ["ATE", "ATT", "ATC"]);
        for (const column of ["estimate", "std.error", "conf.low", "conf.high", "n"]) same(rows.map((row) => row[column]), NUMBERS.causal[`${key}.${column}`], column);
      }
      assert.throws(() => model.augment(X, OF.treatment), /loaded/);
      const small = { numTrees: 5, numBurnIn: 5, numSamples: 10, numChains: 1, seed: 7 };
      const fitted = await bart.bartMachineCausal(X, OF.treatment, OF.y, small);
      const rows = fitted.augment(X, OF.treatment), r = fitted.fitResults();
      assert.deepEqual(Object.keys(rows[0]).slice(0, 5), ["x1", "x2", "g", ".treatment", ".fitted"]);
      rows.forEach((row, i) => assert.deepEqual([row[".cate"], row[".fitted"], row.g], [r.cate_mean[i], (OF.treatment[i] === 1 ? r.mu_1 : r.mu_0)[i], X.g[i]]));

      const forest = (o) => listen(() => bart.bartMachineBcf(X, OF.treatment, OF.y, { ...small, numEffectTrees: 2, verbose: true, ...o }));
      assert.deepEqual((await forest({})).said, TEXTS.bcf);
      assert.deepEqual((await forest({ propensity: Array(N).fill(0.5) })).said, []);
      assert.deepEqual((await forest({ verbose: false })).said, []);

      const info = bart.bartMachineBuildInfo();
      assert.deepEqual(Object.keys(info), ["version", "compiler", "openmp", "kernels", "fast_math"]);
      assert.deepEqual([info.version, info.fast_math], [bart.engineVersion(), false]);
    });

    test("the choice of a GPU", () => {
      try {
        bart.setBartMachineGpu("off");
        assert.equal(bart.bartMachineGpuStatus(), "CPU (no GPU was asked for)");
        bart.setBartMachineGpu();
        assert.match(bart.bartMachineGpuStatus(), /./);
        for (const gpu of bart.bartMachineGpuDevices()) assert.deepEqual(Object.keys(gpu), ["name", "vendor", "backend", "precision", "integrated", "memory"]);
        assert.throws(() => bart.setBartMachineGpu("cuda"), /gpu must be auto, off/);
      } finally {
        bart.setBartMachineGpu("off");
      }
    });
  });
}
