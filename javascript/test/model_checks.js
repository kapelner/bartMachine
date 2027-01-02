// The checks of fitted models against what R gives (bindings/reference/diagnostics, make_diagnostics_reference.R): every number and text exactly, for every kind of model of
// the reference but that with soft splits, which no language has. For the addon and for WebAssembly: modelChecksSuite(name, api, what differs)
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE, THREADS } from "./helper.js";
import { same, valuesFile } from "./diagnostics.js";
import { refused } from "./studies.js";

const FOLDER = join(REFERENCE, "diagnostics");
const WANT = {}, TEXTS = {};
for (const part of ["calibration", "causal", "density", "extrapolation", "predictive", "regions", "survival"]) {
  for (const before of ["", "more_"]) {
    for (const [name, values] of Object.entries(valuesFile(join(FOLDER, `${before}${part}.txt`)))) WANT[`${part}/${name}`] = values;
  }
}
for (const file of ["texts", "more_texts", "printed"]) {
  let name = null;
  for (const line of readFileSync(join(FOLDER, `${file}.txt`), "utf8").replace(/\n$/, "").split("\n")) {
    if (line.startsWith("== ")) TEXTS[(name = (file === "printed" ? "print/" : "") + line.slice(3))] = [];
    else TEXTS[name].push(line);
  }
}

const [header, ...rows] = readFileSync(join(REFERENCE, "wrappers", "data.csv"), "utf8").trimEnd().split("\n").map((line) => line.split(","));
const column = (name) => rows.map((row) => row[header.indexOf(name)]);
const OF = Object.fromEntries(header.filter((name) => name !== "g").map((name) => [name, column(name).map(Number)]));
const X = { x1: OF.x1, x2: OF.x2, g: column("g") }, N = OF.y.length;
const GAPS = { x1: X.x1.map((v, i) => (i >= 2 && i < 73 && (i - 2) % 10 === 0 ? null : v)), x2: X.x2, g: X.g.map((v, i) => (i >= 4 && i < 65 && (i - 4) % 20 === 0 ? null : v)) };
const COUNTS = OF.y_hurdle.map((v) => Math.round(3 * v)); // no value is half
const LEVELS = ["low", "mid", "high"], LEVEL = OF.y.map((v) => (v <= 0.8 ? 0 : v <= 1.6 ? 1 : 2)), LABEL = LEVEL.map((l) => LEVELS[l]);
const UPPER = OF.time.map((t, i) => (OF.event[i] ? t : Infinity));
const FOLDS_VEC = Array.from({ length: N }, (_, i) => [7, 2, 9, 2][i % 4]);
const SOME = [9, 24, 49, 74, 89, 94, 98]; // the levels of the coverage in the reference files
const rev = (v) => [...v].reverse();
const SETTINGS = { numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 1, seed: 11, numThreads: THREADS };

export function modelChecksSuite(name, bart, { threaded }) {
  const call = { seed: 3, numThreads: THREADS };
  const extended = (y, o) => bart.bartMachineExtended(X, y, { ...SETTINGS, ...o });
  // classes in the order low, mid, high: their numbers, as labels are sorted
  const multiclass = (multiclassMethod, o = {}) => bart.bartMachineMulticlass(X, LEVEL, { classification: true, multiclassMethod, ...SETTINGS, ...o });
  const parts = { linearCovariates: ["x2"], randomIntercepts: "g" }, linear = { linearCovariates: ["x2"] };
  const exposure = OF.x1.map((v) => 1 + v);
  // the kind of model, its response, and how it is made
  const kinds = {
    regression: [OF.y, () => bart.bartMachine(X, OF.y, SETTINGS)],
    heteroskedastic: [OF.y, () => extended(OF.y, { heteroskedastic: true, numVarianceTrees: 5 })],
    nonparametric: [OF.y, () => extended(OF.y, { nonparametricErrors: true })],
    log: [OF.time, () => bart.bartMachine(X, OF.time, { ...SETTINGS, responseTransform: "log" })],
    mixed: [OF.y, () => extended(OF.y, parts)],
    censored: [OF.time, () => extended(OF.time, { yUpper: UPPER })],
    poisson: [COUNTS, () => bart.bartMachineCount(X, COUNTS, SETTINGS)],
    negative_binomial: [COUNTS, () => bart.bartMachineCount(X, COUNTS, { ...SETTINGS, family: "negative_binomial", exposure })],
    hurdle: [OF.y_hurdle, () => bart.bartMachineHurdle(X, OF.y_hurdle, SETTINGS)],
    class: [OF.event, () => bart.bartMachine(X, OF.event, { ...SETTINGS, classification: true })],
    ordinal: [LABEL, () => bart.bartMachineOrdinal(X, LABEL, LEVELS, SETTINGS)],
    multiclass: [LEVEL, () => multiclass("probit_independent")],
    class_parts: [OF.event, () => extended(OF.event, { classification: true, ...parts })],
    ordinal_parts: [LABEL, () => bart.bartMachineOrdinal(X, LABEL, LEVELS, { ...SETTINGS, ...linear })],
    log_parts: [OF.time, () => extended(OF.time, { responseTransform: "log", heteroskedastic: true, numVarianceTrees: 5, ...linear })],
    incomplete: [OF.y, () => bart.bartMachine(GAPS, OF.y, { ...SETTINGS, useMissingData: true, missingIndicators: true })],
    sequential: [LEVEL, () => multiclass("sequential")],
    probit: [LEVEL, () => multiclass("probit", { numMc: 50 })],
    logit: [LEVEL, () => multiclass("logit")],
    quantile: [OF.y, () => bart.bartMachine(X, OF.y, { ...SETTINGS, quantile: 0.3, k: 5 })],
    settings: [OF.y, () => bart.bartMachine(X, OF.y, { ...SETTINGS, numTrees: 5, numChains: 2, sSqY: "var" })],
    // log() of another platform can differ from that of the reference by a last bit
    aft: [null, () => extended(WANT["survival/aft.response"], { censored: OF.event.map((e) => e === 0) })],
    discrete: [null, () => bart.bartMachineSurvival(X, OF.time, OF.event, SETTINGS)],
    grid: [null, () => bart.bartMachineSurvival(X, OF.time, OF.event, { ...SETTINGS, numTimePoints: 8 })],
    effect: [null, () => bart.bartMachineCausal(X, OF.treatment, OF.y, SETTINGS)],
  };
  const made = {};
  const model = (kind) => (made[kind] ??= kinds[kind][1]());
  const table = (kind) => (kind === "incomplete" ? GAPS : X);
  const newArguments = (kind) => ({
    newData: table(kind), newY: rev(kinds[kind][0]), ...(["poisson", "negative_binomial"].includes(kind) && { newExposure: OF.x2.map((v) => 1 + v) }),
    ...(kind === "censored" && { newYUpper: rev(UPPER) }),
  });
  const loaded = async (kind) => {
    const m = await model(kind);
    return m instanceof bart.BartMachine ? bart.fromBytes(m.toBytes()) : m.constructor.fromBytes(m.toBytes());
  };

  const compared = new Set(["survival/aft.response"]);
  const equal = (key, values) => {
    assert.ok(key in WANT, key);
    compared.add(key);
    same(values, WANT[key], key);
  };
  const equalText = (key, lines) => {
    compared.add(key);
    assert.deepEqual(lines, TEXTS[key], key);
  };
  const printed = (key, check, digits) => {
    if (`print/${key}` in TEXTS) equalText(`print/${key}`, check.text(digits).split("\n").slice(0, -1));
  };
  const of = (records, field) => records.map((record) => record[field]);
  const equalColumns = (key, records, fields) => {
    for (const [to, field] of Object.entries(fields)) equal(`${key}.${to}`, of(records, field));
  };

  function sameCalibration(kind, check) {
    const key = `calibration/${kind}`;
    equalColumns(key, check.table, { statistic: "statistic", df: "df", p_value: "p_value" });
    assert.ok(check.table.every((row) => row.n === N));
    assert.equal("folds" in check, `${key}.folds` in WANT);
    if ("folds" in check) equal(`${key}.folds`, check.folds);
    if ("pit" in check) {
      assert.deepEqual(of(check.table, "test"), ["location", "spread", "skewness", "omnibus", "coverage"]);
      equal(`${key}.pit`, check.pit);
      equal(`${key}.density`, of(check.histogram, "density"));
      check.histogram.forEach((bin, b) => assert.deepEqual([bin.from, bin.to], [b / check.histogram.length, (b + 1) / check.histogram.length]));
      for (const end of ["lower", "upper"]) equal(`${key}.density_${end}`, [...new Set(of(check.histogram, end))]);
      for (const column of ["from", "to", "n", "coverage", "lower", "upper"]) equal(`${key}.group_${column}`, of(check.coverageByPrediction, column));
      const some = SOME.map((i) => check.coverage[i]);
      equalColumns(key, some, { coverage: "coverage", coverage_lower: "lower", coverage_upper: "upper" });
      assert.deepEqual(of(check.coverage, "level"), Array.from({ length: 99 }, (_, i) => (i + 1) / 100));
      return;
    }
    assert.equal(check.levels.length, kind.startsWith("class") ? 2 : 3);
    assert.deepEqual([...new Set(of(check.table, "level"))].sort(), Object.keys(check.calibrationError).sort());
    equal(`${key}.bin_level`, of(check.bins, "level").map((level) => check.levels.indexOf(level)));
    equalColumns(key, check.bins, { predicted: "predicted", observed: "observed", lower: "lower", upper: "upper", bin_n: "n" });
    equal(`${key}.calibration_error`, check.levels.filter((level) => level in check.calibrationError).map((level) => check.calibrationError[level]));
    equal(`${key}.p_hat`, check.pHat);
  }
  function sameDensity(kind, check) {
    assert.equal(check.table.length, 1);
    assert.equal(check.table[0].n, N);
    equalColumns(`density/${kind}`, check.table, { log_density: "log_density", se: "se", mean: "mean" });
    equal(`density/${kind}.pointwise`, check.pointwise);
  }

  describe(`${name}: the checks of fitted models are R's`, () => {
    const densities = Object.keys(WANT).filter((key) => /^density.*pointwise$/.test(key)).map((key) => key.slice("density/".length, -".pointwise".length)).filter((kind) => kind !== "soft");
    for (const kind of densities) {
      test(`calibration and log density: ${kind}`, async () => {
        if (kind === "settings") return sameDensity(kind, await (await model(kind)).logPredictiveDensity(X, { ...call, kFolds: Infinity }));
        const fresh = kind.endsWith("_new"), base = fresh ? kind.slice(0, -4) : kind;
        const m = await model(base), x = fresh ? null : table(base), o = { ...call, ...(fresh ? newArguments(base) : { kFolds: 3 }) };
        const check = await m.checkCalibration(x, { ...o, numBins: 5 });
        sameCalibration(kind, check);
        if (kind === "multiclass") {
          const words = (lines) => lines.map((line) => line.trim().split(/ +/).map((word) => (LEVELS.includes(word) ? String(LEVELS.indexOf(word)) : word)));
          equalText("print/calibration.multiclass", TEXTS["print/calibration.multiclass"]);
          assert.deepEqual(words(check.text().trimEnd().split("\n")), words(TEXTS["print/calibration.multiclass"]));
        } else printed(`calibration.${kind}`, check);
        const density = await m.logPredictiveDensity(x, o);
        sameDensity(kind, density);
        printed(`density.${kind}`, density);
        assert.ok(!("figure" in density));
        return undefined;
      });
    }
    test("given folds", async () => sameCalibration("given_folds", await (await model("regression")).checkCalibration(X, { ...call, numBins: 5, foldsVec: FOLDS_VEC })));
    test("given groups", async () =>
      sameCalibration("given_groups", await (await model("regression")).checkCalibration(X, { ...call, kFolds: 3, numBins: 5, numGroups: 3, coverageLevel: 0.8 })));

    const PREDICTIVE = { observed: "observed", mean: "mean", lower: "lower", upper: "upper", p_value: "p_value" };
    const samePredictive = (key, check) => {
      equalColumns(`predictive/${key}`, check.table, PREDICTIVE);
      equal(`predictive/${key}.replicated`, check.replicated);
    };
    const statistics = ["mean", "variance", "skewness", "min", "max", "share_zeros"];
    for (const kind of ["regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle"]) {
      test(`posterior predictive: ${kind}`, async () => {
        for (const predictions of ["in_sample", "out_of_fold"]) {
          const check = await (await model(kind)).checkPosteriorPredictive(X, { ...call, statistics, predictions, kFolds: 3, numDraws: 40 });
          samePredictive(kind + (predictions === "in_sample" ? "" : "_folds"), check);
          assert.deepEqual(of(check.table, "statistic"), statistics);
          assert.ok(check.table.every((row) => row.num_draws === 40));
        }
      });
    }
    test("posterior predictive: the defaults, and the user's functions", async () => {
      for (const [key, kind] of [["log_parts", "log_parts"], ["poisson_default", "poisson"]]) {
        const check = await (await model(kind)).checkPosteriorPredictive(X, call);
        samePredictive(key, check);
        equalText(`predictive.${key}`, of(check.table, "statistic"));
        printed(`predictive.${key}`, check);
      }
      const m = await model("poisson"), few = { ...call, numDraws: 40, confLevel: 0.8 };
      const above = (y) => y.filter((v) => v > 2).length / y.length, squares = (y) => y.reduce((sum, v) => sum + v * v, 0);
      const check = await m.checkPosteriorPredictive(X, { ...few, statistics: [{ above }, "max", squares, { max: "min" }, "max"] });
      samePredictive("functions", check);
      equalText("predictive.functions", of(check.table, "statistic"));
      printed("predictive.functions", check);
      // a function that sorts its argument changes nothing for the others
      const sorting = await m.checkPosteriorPredictive(X, { ...few, statistics: { largest: (y) => y.sort().at(-1), above } });
      assert.deepEqual(sorting.table[1], { ...check.table[0], statistic: "above" });
      await refused(m.checkPosteriorPredictive(X, { ...few, statistics: { two: () => [1, 2] } }), /The statistic "two" must return one number for a vector of responses\./);
      await refused(m.checkPosteriorPredictive(X, { ...few, statistics: { none: () => NaN } }), /not defined for the data or for a simulated set: none\./);
      await assert.rejects(m.checkPosteriorPredictive(X, { ...few, statistics: () => { throw new RangeError("mine"); } }), RangeError);
      await refused(m.checkPosteriorPredictive(X, { statistics: ["median"] }), /statistics must have names of statistics \(mean, variance, skewness, min, max, share_zeros\)/);
      await refused(m.checkPosteriorPredictive(X, { statistics: [3] }), /names of statistics or functions/, TypeError);
    });

    test("survival", async () => {
      const summary = { estimate: "estimate", lower: "lower", upper: "upper" };
      const fresh = { newData: X, newTime: rev(OF.time), newEvent: rev(OF.event) };
      const calls = {
        discrete: ["discrete", { kFolds: 3 }], grid: ["grid", { kFolds: 3, times: [0.5, 1, 2] }], aft: ["aft", { kFolds: 3 }], new: ["discrete", { numGroups: 2, ...fresh }],
        aft_new: ["aft", fresh], time: ["censored", { kFolds: 3, logScale: false }], time_new: ["censored", { logScale: false, times: [0.5, 1], numGroups: 1, ...fresh }],
        settings: ["discrete", { confLevel: 0.8, numGroups: 5, foldsVec: FOLDS_VEC }],
      };
      for (const [key, [kind, o]] of Object.entries(calls)) {
        const check = await (await model(kind)).checkSurvivalPredictions(o.newData ? null : X, { ...call, ...o });
        equalColumns(`survival/${key}`, check.summary, summary);
        equalColumns(`survival/${key}`, check.riskGroups, { n: "n", observed: "observed", expected: "expected", statistic: "statistic", p_value: "p_value" });
        equalColumns(`survival/${key}`, check.brier, { time: "time", brier: "brier", brier_km: "brier_km", scaled_brier: "scaled_brier" });
        equalColumns(`survival/${key}`, check.curves, { predicted: "predicted", km: "observed", km_lower: "lower", km_upper: "upper", at_risk: "at_risk" });
        if (key === "grid") equal("survival/grid.survival", check.survival);
        assert.deepEqual([check.survival.rows, check.survival.columns], [N, check.brier.length]);
        printed(`survival.${key}`, check);
        printed(`survival.${key}.digits5`, check, 5);
        assert.ok(check.text().startsWith(check.title));
      }
      const m = await model("discrete");
      await refused(m.checkSurvivalPredictions(X, { newTime: OF.time }), /Give new_data, new_time and new_event together\./);
      await refused(m.checkSurvivalPredictions(null, { ...fresh, newEvent: X.x1.map(() => 0) }), /There are no events, so there is nothing to compare/);
      await refused(m.checkSurvivalPredictions(null, { ...fresh, newEvent: X.x1.map(() => 2) }), /new_event must be 1 \(or TRUE\) for an event/);
      await refused((await model("regression")).checkSurvivalPredictions(X), /needs a model of bart_machine_survival\(\)/);
      await refused(m.checkCalibration(X), /check_calibration\(\) does not support survival models: see check_survival_predictions\(\)\./);
    });

    test("causal assumptions", async () => {
      const given = OF.x1.map((v) => 0.3 + 0.4 * v), causal = (y, o) => bart.bartMachineCausal(X, OF.treatment, y, { ...SETTINGS, ...o });
      const effect = await model("effect"), bcf = await bart.bartMachineBcf(X, OF.treatment, OF.y, { ...SETTINGS, numEffectTrees: 5 });
      const none = await causal(OF.y, { propensity: false, confLevel: 0.9 });
      const calls = {
        folds: [effect, { kFolds: 3 }], model: [effect, { propensity: "model", estimand: "ATT" }], given: [effect, { propensity: given, estimand: "ATC" }],
        binary: [await causal(OF.event, { binary: true }), { kFolds: 3 }], bcf: [bcf, { kFolds: 3 }], scores: [await causal(OF.y, { propensity: given }), { kFolds: 3 }], none: [none, { kFolds: 3 }],
      };
      for (const [key, [m, o]] of Object.entries(calls)) {
        const check = await m.checkCausalAssumptions(X, { ...call, ...o });
        for (const want of Object.keys(WANT).filter((k) => k.startsWith(`causal/${key}.`))) {
          const [field, column] = want.slice(`causal/${key}.`.length).split(".");
          equal(want, column ? of(check[field], column) : check[field]);
        }
        printed(`causal.${key}`, check);
        printed(`causal.${key}.digits5`, check, 5);
      }
      await refused(none.checkCausalAssumptions(X, { propensity: "model" }), /propensity = FALSE/);
      await refused(effect.checkCausalAssumptions(X, { propensity: X.x1.map(() => 0) }), /above 0 and below 1/);
      await refused(effect.checkCausalAssumptions(X, { propensity: [0.5] }), /a score, not missing, for each of the 80 training rows/);
      await refused(effect.checkCausalAssumptions(X, { propensity: "scores" }), /propensity must be one of model/);
      await refused(effect.checkCausalAssumptions(X, { estimand: "ATX" }), /estimand must be one of ATE, ATT, ATC/);
      await refused((await model("poisson")).checkCausalAssumptions(X), /this object has the class "bartMachineCount"/);
      await refused(bcf.checkCalibration(X), /this object has the class "bartMachineBCF"/);
    });

    test("systematic error regions", async () => {
      const calls = { regression: {}, class: {}, poisson: {}, hurdle: {}, deep: { newData: X, newY: rev(OF.y), maxDepth: 3, minSize: 5 },
        elsewhere: { searchIn: { time: OF.time, end_time: OF.end_time } }, mixed: {}, incomplete: {} };
      for (const kind of ["negative_binomial", "hurdle", "class", "censored"]) {
        const { newYUpper: _, ...rest } = newArguments(kind);
        calls[`${kind}_new`] = rest;
      }
      for (const [key, o] of Object.entries(calls)) {
        const kind = ["deep", "elsewhere"].includes(key) ? "regression" : key.replace(/_new$/, "");
        const check = await (await model(kind)).checkSystematicErrorRegions(table(kind), { ...call, numSignFlips: 39, kFolds: 3, ...o });
        equalColumns(`regions/${key}`, check.table, Object.fromEntries(["n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse"].map((c) => [c, c])));
        equal(`regions/${key}.errors`, check.errors);
        equal(`regions/${key}.region_of_record`, check.regionOfRecord);
        equalText(`regions.${key}`, of(check.table, "region"));
        printed(`regions.${key}`, check);
      }
    });

    test("extrapolation", async () => {
      const far = { x1: [-1, 0.2, 0.5, 3, 0.7], x2: [0.5, 0.5, 9, -9, 0.1], g: X.g.slice(0, 5) };
      const firstRows = Object.fromEntries(Object.entries(GAPS).map(([column, values]) => [column, values.slice(0, 5)]));
      for (const kind of ["regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete"]) {
        const check = await (await model(kind)).checkExtrapolation(table(kind), kind === "incomplete" ? firstRows : far, { numThreads: THREADS });
        const key = `extrapolation/${kind}`;
        equal(`${key}.dissimilarity`, of(check.table, "dissimilarity"));
        equal(`${key}.flagged`, of(check.table, "flagged").map((flagged) => (flagged === null ? NaN : Number(flagged))));
        assert.ok(check.table.every(({ flagged }) => flagged === null || typeof flagged === "boolean"));
        equal(`${key}.nearest`, of(check.table, "nearest").map((row) => row + 1)); // from 0 here
        equal(`${key}.training`, check.training);
        equal(`${key}.threshold`, [check.threshold]);
        equal(`${key}.weights`, Object.values(check.weights));
        equalText(`extrapolation.${kind}`, of(check.table, "outside"));
        printed(`extrapolation.${kind}`, check);
      }
    });

    test("every number and text of the reference was compared", () => {
      const soft = (key) => key.split("/").at(-1).startsWith("soft.");
      assert.deepEqual([...Object.keys(WANT), ...Object.keys(TEXTS)].filter((key) => !compared.has(key) && !soft(key)), []);
    });

    test("loaded models", async () => {
      for (const kind of ["regression", "mixed", "log", "class", "ordinal", "multiclass", "poisson", "hurdle"]) {
        const again = await loaded(kind), wrapper = ["poisson", "hurdle"].includes(kind);
        await refused(again.checkCalibration(X), wrapper ? /needs the training data, which a model loaded from a file does not have: rebuild the model\./
          : /check_calibration\(\) needs the training data, which an imported model does not have \(see bart_machine_import\): rebuild the model\./);
        // the model itself still predicts new data
        const check = await again.checkCalibration(null, { ...call, numBins: 5, ...newArguments(kind) });
        same(of(check.table, "statistic"), WANT[`calibration/${kind}_new.statistic`], kind);
        if (["class", "hurdle"].includes(kind)) {
          const regions = await again.checkSystematicErrorRegions(null, { ...call, numSignFlips: 39, ...newArguments(kind) });
          same(of(regions.table, "statistic"), WANT[`regions/${kind}_new.statistic`], kind);
        }
      }
      const survival = await loaded("discrete");
      const check = await survival.checkSurvivalPredictions(null, { ...call, numGroups: 2, newData: X, newTime: rev(OF.time), newEvent: rev(OF.event) });
      same(of(check.summary, "estimate"), WANT["survival/new.estimate"], "survival");
      const other = /needs the training data, which a model loaded from a file does not have/;
      await refused(survival.checkSurvivalPredictions(X), other);
      await refused((await loaded("effect")).checkCausalAssumptions(X), other);
      await refused((await loaded("poisson")).checkPosteriorPredictive(X), other);
      await refused((await loaded("regression")).checkExtrapolation(X, X), /check_extrapolation\(\) needs the training data/);
    });

    test("what is refused", async () => {
      const m = await model("regression"), y = rev(OF.y), all = { newData: X, newY: y };
      await refused(m.checkCalibration(null), /give the table the model was fitted to/);
      const calls = [
        [{ newY: y }, /Give new_data and new_y together\./], [{ newData: X, newY: y.slice(0, 5) }, /new_y must have a value, not missing, for each row of new_data\./],
        [{ newData: X, newY: [null, ...y.slice(1)] }, /new_y must have a value, not missing/], [{ ...all, newYUpper: y }, /new_y_upper is for models built with censored or y_upper/],
        [{ ...all, newExposure: 1 }, /new_exposure is for count models\./], [{ ...all, newData: GAPS }, /new_data has rows with missing values/],
        [{ kFolds: 81 }, /k_folds must be at least 2 and at most the number of rows \(Inf for leave-one-out\)\./], [{ kFolds: NaN }, /k_folds must be at least 2/],
        [{ foldsVec: X.x1.map(() => 4) }, /folds_vec must have at least two folds\./], [{ foldsVec: [1, 2] }, /folds_vec must have the fold of each of the 80 training rows/],
        [{ confLevel: 1 }, /conf_level/], [{ numBins: 1 }, /num_bins/], [{ numBins: 2.5 }, /numBins must be a whole number/],
      ];
      for (const [o, words] of calls) await refused(m.checkCalibration(X, o), words);
      await refused(m.checkCalibration(X, { folds: 3 }), /there is no option folds/, TypeError);
      const at = { newData: X };
      await refused((await model("log")).checkCalibration(X, { ...at, newY: y.map(() => 0) }), /new_y must be positive: the model is one of log\(y\)\./);
      await refused((await model("poisson")).checkCalibration(X, { ...at, newY: y.map(() => 0.5) }), /new_y must have whole numbers: the model is of counts\./);
      await refused((await model("multiclass")).checkCalibration(X, { ...at, newY: [3, ...rev(LEVEL).slice(1)] }), /^new_y has levels the model was not trained on: 3\.$/);
      await refused((await model("ordinal")).logPredictiveDensity(X, { ...at, newY: LABEL.map(() => "none") }), /^new_y has levels the model was not trained on: none\.$/);
      await refused((await model("quantile")).checkCalibration(X), /check_calibration\(\) does not support quantile models \(this one was built with quantile = 0\.3\)/);
      await refused((await model("class")).checkPosteriorPredictive(X), /for the probabilities of a classification model see check_calibration\(\)\./);
      await refused((await model("censored")).checkPosteriorPredictive(X), /check_posterior_predictive\(\) does not support censored responses/);
      await refused(m.checkPosteriorPredictive(X, { predictions: "all" }), /predictions must be one of in_sample, out_of_fold/);
      await refused((await model("ordinal")).checkSystematicErrorRegions(X), /binary classification models, not for ordinal ones, which have an error per level\./);
      await refused((await model("censored")).checkSystematicErrorRegions(X), /does not support censored responses, whose errors are not known/);
      await refused(m.checkSystematicErrorRegions(X, { searchIn: { a: [1, 1, 1, 1, 1] } }), /search_in must have a row for each of the 80 records; it has 5\./);
      await refused((await model("poisson")).checkExtrapolation(X, X), /for models of bartMachine\(\)/);
      await refused(m.checkExtrapolation(X), /new_data/);
    });

    test("stopping, threads and a freed model", async () => {
      const m = await model("mixed");
      // models of many draws: the engine first reports after 0.1 seconds, and with threads JavaScript's answer reaches it later still, so a shorter check would be done by then
      const settings = { ...SETTINGS, numSamples: 5000 };
      const long = {
        regression: await bart.bartMachine(X, OF.y, settings), mixed: await bart.bartMachineExtended(X, OF.y, { ...settings, ...parts }),
        ordinal: await bart.bartMachineOrdinal(X, LABEL, LEVELS, settings), multiclass: await multiclass("probit_independent", settings),
        poisson: await bart.bartMachineCount(X, COUNTS, settings), hurdle: await bart.bartMachineHurdle(X, OF.y_hurdle, settings),
      };
      for (const fitted of Object.values(long)) await refused(fitted.checkCalibration(X, { kFolds: Infinity, onProgress: () => false }), /./, "INTERRUPTED");
      const effect = await bart.bartMachineCausal(X, OF.treatment, OF.y, settings);
      await refused(effect.checkCausalAssumptions(X, { kFolds: Infinity, onProgress: () => false }), /./, "INTERRUPTED");
      const stop = new AbortController();
      await assert.rejects(long.mixed.checkCalibration(X, { kFolds: Infinity, signal: stop.signal, onProgress: () => stop.abort() }), { name: "AbortError" });
      if (threaded) {
        const [one, two] = await Promise.all([1, 2].map((numThreads) => m.checkCalibration(X, { seed: 3, kFolds: 3, numThreads })));
        assert.deepEqual({ ...one, figure: null }, { ...two, figure: null });
      }
      const again = await loaded("regression");
      again.free();
      await refused(again.checkCalibration(X), /the model was freed/);
    });

    test("the figures and the texts", async () => {
      const few = { ...call, kFolds: 3 }, m = await model("mixed");
      const one = [await (await model("ordinal")).checkCalibration(X, few), await m.checkCalibration(X, few), await (await model("poisson")).checkPosteriorPredictive(X, call),
        await m.checkSystematicErrorRegions(X, few), await m.checkExtrapolation(X, X)];
      const several = [[await (await model("discrete")).checkSurvivalPredictions(X, few), ["brier", "riskGroups"]],
        [await (await model("effect")).checkCausalAssumptions(X, few), ["overlap", "balance", "sensitivity"]]];
      for (const [check, names] of several) assert.deepEqual(Object.keys(check.figures), names);
      for (const figure of [...one.map((check) => check.figure), ...several.flatMap(([check]) => Object.values(check.figures))]) {
        assert.ok(figure instanceof bart.Figure);
        const [{ panels }] = figure.description;
        assert.ok(panels.length > 0 && panels.every((panel) => panel.layers.length > 0));
        assert.equal(figure.pixels().height, Math.max(600, 230 * panels.length));
      }
      const without = await m.checkCalibration(X, { ...few, plot: false });
      assert.equal(without.figure, null);
      assert.deepEqual(without.plot().description, one[1].figure.description);
      assert.ok(without instanceof bart.ModelCheck && String(without) === without.text());
      const density = await m.logPredictiveDensity(X, few);
      assert.throws(() => density.plot(), /no plot/);
      assert.throws(() => density.text(1.5), /digits/);
    });
  });
}
