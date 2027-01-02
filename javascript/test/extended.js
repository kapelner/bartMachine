// The models whose sampler does more than the trees, and Bayesian causal forests, against what R gives (bindings/reference/extended,
// make_extended_reference.R): the bytes of the files, every number exactly, and R's texts (with 2 threads, the build time masked). For the addon and for
// WebAssembly: extendedSuite(name, api, what differs)
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE } from "./helper.js";
import { first, same, sameResults, valuesFile } from "./diagnostics.js";
import { listen, refused } from "./studies.js";

const FOLDER = join(REFERENCE, "extended");
const [header, ...rows] = readFileSync(join(REFERENCE, "wrappers", "data.csv"), "utf8").trimEnd().split("\n").map((line) => line.split(","));
const column = (name) => rows.map((row) => row[header.indexOf(name)]);
const numbers = (name) => column(name).map(Number);
export const X = { x1: numbers("x1"), x2: numbers("x2"), g: column("g") };
const Y = numbers("y");
export const N = Y.length;
export const OF = { y: Y, treatment: numbers("treatment"), event: numbers("event"), time: numbers("time") };
const LEVELS = ["low", "mid", "high"];
const LEVEL = Y.map((v) => LEVELS[v <= 0.8 ? 0 : v <= 1.6 ? 1 : 2]);
const LOG_TIME = readFileSync(join(FOLDER, "censored_response.txt"), "utf8").trim().split(" ").slice(1).map(Number);
export const OPTIONS = { numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7 };
const NEW = Object.fromEntries(Object.entries(X).map(([name, values]) => [name, [...values.slice(0, 9), values[0]]]));
const MD5 = "bcf.md5";
const TEXTS = {};
{
  let name = null;
  for (const line of readFileSync(join(FOLDER, "messages.txt"), "utf8").trimEnd().split("\n")) {
    if (line.startsWith("== ")) TEXTS[(name = line.slice(3))] = [];
    else TEXTS[name].push(line);
  }
}
// The last text of the file has lost the blank lines at its end above
const trimmed = (lines) => lines.join("\n").replace(/\n+$/, "");
const sameText = (name, text) => assert.equal(trimmed(text.replace(/built in [0-9.e-]+ secs on [0-9]+ cores?,/, "built in <time> secs on 2 cores,").split("\n")), trimmed(TEXTS[name]));

export const models = (bart) => ({
  mixed: ["random_intercepts", (o) => bart.bartMachineExtended(X, Y, { linearCovariates: "x2", randomIntercepts: "g", ...o })],
  mixed_class: ["random_intercepts", (o) => bart.bartMachineExtended(X, numbers("event"), { classification: true, randomIntercepts: "g", ...o })],
  censored: ["censored", (o) => bart.bartMachineExtended(X, LOG_TIME, { censored: numbers("event").map((e) => e === 0), ...o })],
  interval: ["linear_part", (o) => bart.bartMachineExtended(X, Y, { yUpper: Y.map((v, i) => v + (i % 3 === 0 ? 0.5 : 0)), linearCovariates: ["x2"], ...o })],
  ordinal: ["ordinal", (o) => bart.bartMachineOrdinal(X, LEVEL, LEVELS, { linearCovariates: ["x2"], ...o })],
  ordinal_cloglog: ["ordinal", (o) => bart.bartMachineOrdinal(X, LEVEL, LEVELS, { ordinalLink: "cloglog", ...o })],
  heteroskedastic: ["heteroskedastic", (o) => bart.bartMachineExtended(X, Y, { heteroskedastic: true, numVarianceTrees: 5, ...o })],
  heteroskedastic_prior: ["heteroskedastic", (o) => bart.bartMachineExtended(X, Y, { heteroskedastic: true, numVarianceTrees: 5, variancePriorSd: 0.5, ...o })],
  of_log: ["log_response", (o) => bart.bartMachine(X, numbers("time"), { responseTransform: "log", ...o })],
  of_log_mixed: ["log_response", (o) => bart.bartMachineExtended(X, numbers("time"),
    { responseTransform: "log", linearCovariates: "x2", randomIntercepts: "g", heteroskedastic: true, numVarianceTrees: 5, ...o })],
});

export function extendedSuite(name, bart, { threaded }) {
  test(`${name}: the prior of the variance forest`, async () => {
    const fit = (variancePriorSd) => bart.bartMachineExtended(X, Y, { heteroskedastic: true, numVarianceTrees: 5, ...OPTIONS, variancePriorSd });
    const same = await fit(1.5), other = await fit(0.5);
    assert.ok(Buffer.from(same.toBytes()).equals(readFileSync(join(FOLDER, "heteroskedastic.bart"))));
    assert.deepEqual([same.summaryValues().variance_prior_sd, other.summaryValues().variance_prior_sd], [undefined, 0.5]);
    const { sigsq_mean, noise_sd_min, noise_sd_median, noise_sd_max } = same.summaryValues(), glance = same.glance(); // the numbers are checked against R's with the summaries
    assert.ok(Number.isNaN(sigsq_mean) && Number.isNaN(glance.sigma) && noise_sd_min < noise_sd_median && noise_sd_median < noise_sd_max);
    assert.deepEqual([glance.noise_sd_min, glance.noise_sd_median, glance.noise_sd_max], [noise_sd_min, noise_sd_median, noise_sd_max]);
    const sds = (await same.predict(X)).sd_mean;
    assert.deepEqual([Math.min(...sds), Math.max(...sds)], [noise_sd_min, noise_sd_max]);
    assert.ok(Number.isNaN(bart.fromBytes(same.toBytes()).glance().noise_sd_max));
    for (const wrong of [0, 0.001, 11, NaN]) await refused(fit(wrong), /between 0.01 and 10/);
    const few = { numBurnIn: 5, numSamples: 10, numChains: 1, seed: 1, variancePriorSd: 0.5 };
    await refused(bart.bartMachineExtended(X, Y, { randomIntercepts: "g", ...few }), /needs heteroskedastic/);
    await refused(bart.kFoldCv(X, Y, {}, few), /needs heteroskedastic/);
    await refused(bart.bartMachineCV(X, Y, { numTreesCvs: [5], kCvs: [2], ...few }), /needs heteroskedastic/);
  });

  describe(`${name}: the models whose sampler does more than the trees are R's`, () => {
    for (const [model, [kind, fit]] of Object.entries(models(bart))) {
      test(model, async () => {
        const file = readFileSync(join(FOLDER, `${model}.bart`)), want = valuesFile(join(FOLDER, `${model}.txt`));
        const fitted = await fit({ ...OPTIONS, numThreads: 2 });
        assert.ok(Buffer.from(fitted.toBytes()).equals(file));
        if (threaded) assert.ok(Buffer.from((await fit({ ...OPTIONS, numThreads: 1 })).toBytes()).equals(file));
        const loaded = bart.fromBytes(new Uint8Array(file));
        assert.ok(loaded instanceof bart.ExtendedModel && Buffer.from(loaded.toBytes()).equals(file));
        const fresh = model.includes("mixed") ? { ...NEW, g: [...NEW.g.slice(0, 9), "d"] } : NEW; // the reference's tenth row: a new group
        for (const [m, state] of [[fitted, "fit"], [loaded, "loaded"]]) {
          const compared = new Set();
          const check = (prefix, results) => {
            for (const [key, values] of Object.entries(results)) {
              if (!(prefix + key in want)) continue;
              same(values, want[prefix + key], `${state} ${prefix}${key}`);
              compared.add(prefix + key);
            }
          };
          assert.deepEqual([m.kind, m.numSamples, m.censored, m.heteroskedastic, m.logResponse],
            [kind, 100, ["censored", "interval"].includes(model), ["heteroskedastic", "heteroskedastic_prior", "of_log_mixed"].includes(model), model.startsWith("of_log")]);
          assert.deepEqual(m.columns.map((c) => c.name).sort(), ["g", "x1", "x2"]);
          const all = await m.predict(fresh, { keepDraws: true, numThreads: 2 });
          check("", all);
          assert.deepEqual(Object.keys(all).filter((key) => !(key in want) && !["class_draws", "y_hat", "unreliable_means"].includes(key)), []);
          if (m.heteroskedastic) same((await m.bartMachineGetSdPosterior(fresh, { numThreads: 2 })).data, want.sd_draws, "bartMachineGetSdPosterior");
          else await refused(m.bartMachineGetSdPosterior(fresh), /not built with heteroskedastic = true/);
          assert.ok(!("draws" in (await m.predict(fresh))));
          if ("beta" in want || "tau_sq" in want) check("", m.getLinearPart());
          else assert.throws(() => m.getLinearPart(), /neither/);
          if (m.ordinal) {
            check("", { cutpoints: m.getCutpoints() });
            assert.deepEqual([...m.classes], LEVELS);
            assert.deepEqual(await m.predictClass(fresh), want.class.map((k) => LEVELS[k]));
          } else assert.throws(() => m.getCutpoints(), /ordinal/);
          if (model === "censored") check("aft.", await m.bartMachineAftSurvival(NEW, [0.5, 1, 2], { keepDraws: true, numThreads: 2 }));
          else if (model !== "interval") await assert.rejects(m.bartMachineAftSurvival(NEW, [0.5, 1, 2]), bart.BartError);
          assert.deepEqual(Object.keys(want).filter((key) => !compared.has(key)), []);
          sameText(`${model}.${state}`, m.summary());
          const trees = m.trees();
          assert.ok(trees instanceof bart.BartMachine && trees.getVarCountsOverChain().data.some((c) => c > 0));
          assert.equal(trees.columns.length, 3 - m.linearCovariates.length - (m.randomIntercepts === null ? 0 : 1));
        }
        const mean = fitted.fitResults().in_sample_mean, again = (await fitted.predict(X)).mean;
        // of a model of log(y) it is on the scale of log(y)
        assert.ok(mean.length === N && (fitted.logResponse || mean.every((v, i) => Math.abs(v - again[i]) <= 1e-12 * Math.abs(again[i]))));
        assert.deepEqual(loaded.fitResults(), {});
        const more = { ...first(X, 3), extra: [1, 2, 3] };
        assert.deepEqual((await listen(() => fitted.predict(more))).warned, []);
        assert.match((await listen(() => fitted.predict(more, { verbose: true }))).warned[0], /^    extra$/m);
        fitted.free();
        await refused(fitted.predict(fresh), /was freed/);
      });
    }

    test("convergence diagnostics, with f(x) of the whole model", async () => {
      const all = valuesFile(join(FOLDER, "convergence.txt"));
      const printed = {};
      for (const part of readFileSync(join(FOLDER, "convergence_messages.txt"), "utf8").split(/^== /m).slice(1)) {
        const end = part.indexOf("\n");
        printed[part.slice(0, end)] = part.slice(end + 1);
      }
      const check = (model, d, shown = 10) => {
        assert.ok(d instanceof bart.ConvergenceDiagnostics);
        const prefix = `${model}.`, names = Object.keys(all).filter((key) => key.startsWith(prefix));
        sameResults(d, Object.fromEntries(names.map((key) => [key.slice(prefix.length), all[key]])));
        assert.equal(d.text(shown), printed[model]);
      };
      for (const [model, [, fit]] of Object.entries(models(bart))) {
        const m = await fit({ ...OPTIONS, numThreads: 2 });
        check(model, await m.bartMachineConvergenceDiagnostics(X, { numThreads: 2 }));
        if (["mixed", "ordinal", "of_log"].includes(model)) {
          check(`${model}_loaded`, await bart.fromBytes(new Uint8Array(readFileSync(join(FOLDER, `${model}.bart`)))).bartMachineConvergenceDiagnostics());
        }
        if (model !== "mixed") continue;
        check("mixed_rows", await m.bartMachineConvergenceDiagnostics(X, { rows: [4, 0, 59, 21, 36], rhatThreshold: 1.05, gewekeFrac1: 0.2, gewekeFrac2: 0.4, gewekeZThreshold: 1 }), 1);
        await refused(m.bartMachineConvergenceDiagnostics(null, { rows: [1] }), /training data/);
        await assert.rejects(m.bartMachineConvergenceDiagnostics({ x1: X.x1, g: X.g }));
      }
    });

    test("what they hold, and rows of numbers", async () => {
      const mixed = await models(bart).mixed[1](OPTIONS);
      assert.deepEqual([mixed.linearCovariates, mixed.randomIntercepts, mixed.groups, mixed.classes], [["x2"], "g", ["a", "b", "c"], null]);
      await refused(mixed.predictClass(NEW), /regression/);
      const binary = await models(bart).mixed_class[1](OPTIONS);
      assert.deepEqual([...binary.classes], [0, 1]);
      const { mean } = await binary.predict(NEW);
      assert.deepEqual(await binary.predictClass(NEW, { probRuleClass: 0.7 }), Array.from(mean, (p) => (p > 0.7 ? 1 : 0)));
      assert.deepEqual([...bart.fromBytes(binary.toBytes()).classes], ["0", "1"]);
      const M = X.x1.map((v, i) => [v, X.x2[i]]);
      const model = await bart.bartMachineExtended(M, Y, { linearCovariates: "x2", ...OPTIONS });
      const byName = { x2: X.x2.slice(0, 5), x1: X.x1.slice(0, 5) }, loaded = bart.fromBytes(model.toBytes());
      const got = (await model.predict(M.slice(0, 5))).mean;
      assert.deepEqual(got, (await model.predict(byName)).mean);
      assert.deepEqual(got, (await loaded.predict(byName)).mean);
      await refused(loaded.predict(M.slice(0, 5)), /order of the columns/);
      const trees = await bart.bartMachineExtended(M, Y, { heteroskedastic: true, numVarianceTrees: 5, ...OPTIONS }); // the file has the order of these columns
      assert.deepEqual((await bart.fromBytes(trees.toBytes()).predict(M.slice(0, 5))).mean, (await trees.predict(M.slice(0, 5))).mean);
    });

    test("models of log(y)", async () => {
      const want = valuesFile(join(FOLDER, "of_log_cv.txt")), time = numbers("time"), foldsVec = time.map((_, i) => i % 3);
      const log = { responseTransform: "log" }, folds = { kFolds: 3, foldsVec, ...log };
      const cv = await bart.kFoldCv(X, time, {}, { ...folds, ...OPTIONS });
      same(cv.predictions, want["cv.y_hat"], "cv.y_hat");
      for (const key of ["L1_err", "L2_err", "rmse", "PseudoRsq"]) same(cv.errors[key], want[`cv.${key}`], key);
      const { numTrees, ...others } = OPTIONS;
      const tuned = await bart.bartMachineCV(X, time, { numTreesCvs: [5, 10], kCvs: [2, 3], nuQCvs: [[3, 0.9]], ...folds, ...others });
      same(["k", "nu", "q", "num_trees", "oos_error", "alpha"].flatMap((key) => Array.from(tuned.cvStats[key])), want["tuned.stats"], "tuned.stats");
      assert.ok(tuned.model instanceof bart.ExtendedModel && tuned.model.logResponse);
      same((await tuned.model.predict(first(X, 9))).mean, want["tuned.mean"], "tuned.mean");

      const forest = { numVarianceTrees: 5, ...folds };
      const varying = await bart.kFoldCv(X, time, {}, { heteroskedastic: true, lossFunction: "log_density", ...forest, ...OPTIONS });
      same(varying.predictions, want["cv_hetero.y_hat"], "cv_hetero.y_hat");
      same(varying.pointwiseLogDensity, want["cv_hetero.pointwise_log_density"], "cv_hetero.pointwise_log_density");
      for (const [key, values] of Object.entries(varying.errors)) same(values, want[`cv_hetero.${key}`], `cv_hetero.${key}`);
      const either = await bart.bartMachineCV(X, time, { numTreesCvs: [5, 10], kCvs: [2, 3], nuQCvs: [[3, 0.9]], heteroskedasticCvs: [false, true], ...forest, ...others });
      const columns = ["k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic"];
      same(columns.flatMap((key) => Array.from(either.cvStats[key])), want["tuned_hetero.stats"], "tuned_hetero.stats");
      assert.ok(either.model.logResponse && either.model.heteroskedastic === (either.cvStats.heteroskedastic[0] === 1));
      same((await either.model.predict(first(X, 9))).mean, want["tuned_hetero.mean"], "tuned_hetero.mean");

      const model = await bart.bartMachine(X, time, { ...log, ...OPTIONS }), ofLog = await bart.bartMachine(X, time.map(Math.log), OPTIONS);
      const f = await ofLog.bartMachineGetPosterior(X), sigsqs = ofLog.getSigsqs(), S = sigsqs.length;
      const byHand = X.x1.map((_, i) => Array.from(sigsqs, (s, g) => Math.exp(f.get(i, g) + s / 2)).reduce((a, b) => a + b) / S);
      const { mean } = await model.predict(X);
      assert.ok(mean.every((v, i) => Math.abs(v - byHand[i]) <= 1e-10 * byHand[i]));
      assert.ok((await bart.bartMachine(X, time, { responseTransform: "none", ...OPTIONS })) instanceof bart.BartMachine);
      const least = Math.min(...time);
      await refused(bart.bartMachine(X, time.map((t) => t - least), { ...log, ...OPTIONS }), /needs y > 0/);
      await refused(bart.bartMachine(X, column("event"), { ...log, ...OPTIONS }), /for regression/);
      await refused(bart.bartMachine(X, time, { responseTransform: "sqrt", ...OPTIONS }), /"none" or "log"/);
      await refused(bart.bartMachineExtended(X, time, { censored: numbers("event").map((e) => e === 0), ...log, ...OPTIONS }), /censored/);
      await refused(bart.covImportanceTest(X, time, { numPermutations: 2, ...log, ...OPTIONS }), /response_transform/);
      await refused(bart.bartMachineArr(X, time, 2, { ...log, ...OPTIONS }), /array of models/);
    });

    test("refusals, and stopping a fit", async () => {
      const fit = (given, y = Y) => bart.bartMachineExtended(X, y, { ...OPTIONS, ...given });
      await refused(fit({}), /none of the parts/);
      await refused(fit({ linearCovariates: "x9" }), /x9/);
      await refused(fit({ linearCovariates: "g" }), /numbers/);
      await refused(fit({ linearCovariates: ["x1", "x1"] }), /twice/);
      await refused(fit({ randomIntercepts: "x1" }), /factor/);
      await refused(fit({ yUpper: Y.map((v) => v - 1) }), /below y/);
      await refused(fit({ linearCovariates: ["x1", "x2"], randomIntercepts: "g" }), /at least one predictor/);
      await refused(fit({ censored: Y.map(() => true), yUpper: Y }), /not both/);
      await refused(fit({ censored: [true] }), /true or false/);
      await refused(fit({ linear: ["x1"] }), /no option linear/, TypeError);
      await refused(fit({ heteroskedastic: 1 }), /boolean/, TypeError);
      await refused(fit({ heteroskedastic: true, classification: true }, numbers("event")), /./);
      await refused(fit({ heteroskedastic: true, numSamples: 100000, onProgress: () => false }), /stopped/, "INTERRUPTED");
      await refused(bart.bartMachineOrdinal(X, LEVEL, [...LEVELS, "top"], OPTIONS), /level/);
      await refused(bart.bartMachineOrdinal(X, LEVEL, ["low", "mid"], OPTIONS), /not one of the levels/);
      await refused(bart.bartMachineOrdinal(X, LEVEL, LEVELS, { ...OPTIONS, ordinalLink: "logit" }), /ordinalLink must be/);
      await refused(bart.bartMachineOrdinal(X, LEVEL, LEVELS, { ...OPTIONS, ordinalLink: "cloglog", linearCovariates: "x2" }), /./);
      const bcf = new Uint8Array(readFileSync(join(FOLDER, "bcf_given.bart")));
      assert.throws(() => bart.ExtendedModel.fromBytes(bcf), /another kind/);
      const mixed = new Uint8Array(readFileSync(join(FOLDER, "mixed_class.bart")));
      assert.throws(() => bart.fromBytes(mixed, { classes: [0, 1] }), /only a classification/);
    });
  });

  describe(`${name}: Bayesian causal forests are R's`, () => {
    const scores = X.x1.map((v) => 0.3 + 0.4 * v), treatment = numbers("treatment");
    const fit = (given, more = {}) => bart.bartMachineBcf(X, treatment, Y, { ...OPTIONS, numEffectTrees: 5, numThreads: 2, ...(given ? { propensity: scores } : {}), ...more });
    for (const model of ["bcf", "bcf_given"]) {
      test(model, async () => {
        const given = model === "bcf_given", want = valuesFile(join(FOLDER, `${model}.txt`));
        const shares = [];
        const fitted = await fit(given, { onProgress: (share) => void shares.push(share) });
        assert.ok(shares.every((s, i) => s >= 0 && s <= 1 && (i === 0 || s >= shares[i - 1])));
        const file = Buffer.from(fitted.toBytes());
        if (given) assert.ok(file.equals(readFileSync(join(FOLDER, "bcf_given.bart"))));
        else assert.equal(createHash("md5").update(file).digest("hex"), TEXTS[MD5][0]);
        if (threaded) assert.ok(Buffer.from((await fit(given, { numThreads: 1 })).toBytes()).equals(file));
        const loaded = bart.fromBytes(new Uint8Array(file));
        assert.ok(loaded instanceof bart.BcfModel && Buffer.from(loaded.toBytes()).equals(file));
        const nine = first(X, 9), at = given ? { propensity: scores.slice(0, 9) } : {};
        for (const [m, state] of [[fitted, "fit"], [loaded, "loaded"]]) {
          const effects = await m.bcfEffects(nine, { ...at, numThreads: 2 });
          for (const key of ["ate_draws", "cate_mean", "cate_draws", "cate_lower", "cate_upper", "mu_0", "mu_1"]) same(effects[key], want[key], key);
          const summary = m.summaryValues();
          same(summary.ate_draws, want.ate_draws_training, "ate_draws_training");
          assert.deepEqual([summary.num_units[0], summary.num_treated[0]], [N, treatment.reduce((a, b) => a + b)]);
          sameText(`${model}.${state}`, m.summary());
          assert.deepEqual([m.kind, m.numSamples, m.numTrees, m.numEffectTrees, m.estimatedPropensity], ["bcf", 100, 10, 5, !given]);
          assert.deepEqual(m.columns.map((c) => c.name), ["x1", "x2", "g"]);
          const { warned } = await listen(() => m.bcfEffects({ ...nine, extra: nine.x1 }, { ...at, verbose: true }));
          assert.match(warned[0], /^    extra$/m);
        }
        const got = { ...fitted.summaryValues(), ...fitted.fitResults() };
        for (const key of ["estimates", "num_averaged", "num_flagged", "att_draws", "sd_factual", "sd_counterfactual", "flagged"]) same(got[key], want[`causal.${key}`], key);
        same(got.propensity, want.propensity, "propensity");
        assert.equal(fitted.estimates().estimate[0], want["causal.estimates"][0]);
        assert.deepEqual(loaded.fitResults(), {});
        assert.throws(() => loaded.estimates(), /only the draws/);
        if (given) await refused(fitted.bcfEffects(nine), /propensity scores/);
      });
    }

    test("refusals, stopping a fit, and the defaults", async () => {
      await refused(bart.bartMachineBcf(X, treatment.map(() => 1), Y, OPTIONS), /both values/);
      await refused(bart.bartMachineBcf({ ...X, x1: [NaN, ...X.x1.slice(1)] }, treatment, Y, { ...OPTIONS, impute: false }), /missing/);
      await refused(fit(true, { overlapRule: "max" }), /overlapRule/);
      await refused(fit(true, { effectK: "2" }), /effectK must be a number/, TypeError);
      await refused(fit(true, { numSamples: 100000, onProgress: () => false }), /stopped/, "INTERRUPTED");
      const causal = new Uint8Array(readFileSync(join(REFERENCE, "wrappers", "causal.bart")));
      assert.throws(() => bart.BcfModel.fromBytes(causal), bart.BartError);
      const small = await bart.bartMachineBcf(X, treatment, Y, { propensity: scores, numBurnIn: 5, numSamples: 10, numChains: 1, seed: 1 });
      assert.deepEqual([small.numTrees, small.numEffectTrees], [200, 50]); // the engine's defaults of this model, R's
    });
  });
}
