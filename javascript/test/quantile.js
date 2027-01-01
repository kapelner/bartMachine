// Quantile models against what R gives (bindings/reference/quantile, make_quantile_reference.R): the bytes of the files, every number exactly, and R's texts.
// For the addon and for WebAssembly: quantileSuite(name, api, what differs)
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE } from "./helper.js";
import { same, valuesFile } from "./diagnostics.js";
import { OF, OPTIONS, X } from "./extended.js";
import { refused } from "./studies.js";

const FOLDER = join(REFERENCE, "quantile"), { y: Y } = OF;
const NEW = Object.fromEntries(Object.entries(X).map(([name, values]) => [name, [...values.slice(0, 9), values[0]]]));
const TEXTS = Object.fromEntries(readFileSync(join(FOLDER, "messages.txt"), "utf8").split(/^== /m).slice(1).map((part) => [part.slice(0, part.indexOf("\n")), part.slice(part.indexOf("\n") + 1)]));
const MODELS = { upper: { quantile: 0.8 }, upper_k2: { quantile: 0.8, k: 2 }, mixed: { quantile: 0.3, linearCovariates: "x2", randomIntercepts: "g" } };
const ERRORS = ["check_loss", "PseudoR1", "share_below"];

export function quantileSuite(name, bart, { threaded }) {
  describe(`${name}: quantile models are R's`, () => {
    const bytes = async (options) => Buffer.from((await bart.bartMachine(X, Y, { ...OPTIONS, ...options })).toBytes());
    for (const [model, given] of Object.entries(MODELS)) {
      test(model, async () => {
        const file = readFileSync(join(FOLDER, `${model}.bart`)), want = valuesFile(join(FOLDER, `${model}.txt`));
        const fitted = await bart.bartMachineExtended(X, Y, { ...OPTIONS, ...given, numThreads: 2 });
        assert.ok(Buffer.from(fitted.toBytes()).equals(file));
        if (model !== "mixed") assert.ok((await bytes({ ...given, numThreads: threaded ? 1 : 2 })).equals(file));
        const loaded = bart.fromBytes(new Uint8Array(file));
        assert.ok(loaded instanceof bart.ExtendedModel && Buffer.from(loaded.toBytes()).equals(file));
        const fresh = model === "mixed" ? { ...NEW, g: [...NEW.g.slice(0, 9), "d"] } : NEW; // the reference's tenth row: a new group
        for (const [m, state] of [[fitted, "fit"], [loaded, "loaded"]]) {
          assert.deepEqual([m.kind, m.quantile, m.logResponse], ["quantile", given.quantile, false]);
          const { y_hat: predicted, ...all } = await m.predict(fresh, { keepDraws: true, numThreads: 2 });
          assert.deepEqual(predicted, all.mean);
          assert.deepEqual(Object.keys(all).sort(), ["draws", "lower", "mean", "upper"]);
          for (const [key, values] of Object.entries({ ...all, ...(model === "mixed" ? m.getLinearPart() : {}) })) same(values, want[key], `${state} ${key}`);
          same(m.trees().getSigsqs(), want.sigsqs, "sigsqs");
          assert.equal(m.summary().replace(/built in [0-9.e-]+ secs on [0-9]+ cores?,/, "built in <time> secs on 2 cores,"), TEXTS[`${model}.${state}`]);
          const { yHat, e, ...errors } = await m.bartPredictForTestData(X, [...Y].reverse());
          same(yHat, want["test.y_hat"], "yHat");
          same(e, want["test.e"], "e");
          assert.deepEqual(Object.keys(errors), ERRORS);
          for (const key of ERRORS) same([errors[key]], want[`test.${key}`], key);
          const s = m.summaryValues(), g = m.glance();
          assert.ok(!("rmse" in s) && !("normality_p_val" in s));
          for (const key of ["quantile", "prior_k", "sigsq_mean", ...(state === "fit" ? [...ERRORS, "rhat", "sig_sq_est"] : [])]) same([s[key]], want[`summary.${key}`], key);
          for (const key of ["sigma", "rmse", "r.squared", "quantile", ...(state === "fit" ? ["rhat", "check_loss", "pseudo.r1"] : [])]) same([g[key]], want[`glance.${key}`], key);
          const no = /does not support quantile models \(this one was built with quantile = 0\.[38]\)/;
          await refused(m.trees().calcPredictionIntervals(X), no);
          assert.throws(() => m.checkAssumptionErrorNormality({ plot: false }), no);
          assert.throws(() => m.summary({ newData: X, newY: Y }), no);
        }
        same([...fitted.fitResults().check_loss], want["summary.check_loss"], "fitResults()");
      });
    }

    test("k_fold_cv, the default of k, and what is refused", async () => {
      const want = valuesFile(join(FOLDER, "cv.txt")), foldsVec = Y.map((_, i) => i % 3);
      for (const [model, given] of [["upper", {}], ["upper_k2", { k: 2 }]]) {
        const cv = await bart.kFoldCv(X, Y, {}, { ...OPTIONS, ...given, quantile: 0.8, kFolds: 3, foldsVec });
        same(cv.predictions.data, want[`${model}.y_hat`], "predictions");
        assert.deepEqual(Object.keys(cv.errors), ERRORS);
        for (const key of ERRORS) same(cv.errors[key], want[`${model}.${key}`], key);
        assert.deepEqual(cv.oosError, cv.errors.check_loss);
      }
      const usual = await bytes({ quantile: 0.8 });
      assert.ok(usual.equals(await bytes({ quantile: 0.8, k: 5 })) && usual.equals(await bytes({ quantile: 0.8, k: null })) && !usual.equals(await bytes({ quantile: 0.8, k: 2 })));
      assert.ok((await bytes({})).equals(await bytes({ k: 2 })) && (await bytes({})).equals(await bytes({ quantile: null })));
      const no = (message, options, fit = bart.bartMachineExtended, y = Y) => refused(fit(X, y, { ...OPTIONS, quantile: 0.5, ...options }), message);
      for (const quantile of [0, 1, -0.1, 1.1, NaN]) {
        await no(/strictly between 0 and 1/, { quantile });
        await no(/strictly between 0 and 1/, { quantile }, (x, y, o) => bart.kFoldCv(x, y, {}, o));
      }
      await no(/censored/, { censored: OF.event.map((e) => e === 0) });
      await no(/censored/, { yUpper: Y.map((v) => v + 1) });
      await no(/heteroskedastic/, { heteroskedastic: true });
      await no(/exp\(\) of the predictions/, { responseTransform: "log" });
      await no(/num_warm_start/, { numWarmStart: 2 });
      await no(/must be numeric/, {}, bart.bartMachine, Y.map((v) => (v > 1 ? "a" : "b")));
      await no(/check loss/, { kFolds: 2, numTrees: null }, bart.bartMachineCV); // the grid has the numbers of trees
      await no(/quantile models/, {}, (x, y, o) => bart.bartMachineArr(x, y, 2, o));
      await no(/quantile models/, { numPermutations: 2 }, bart.covImportanceTest);
      const plain = await bart.bartMachineExtended(X, Y, { ...OPTIONS, linearCovariates: "x2" });
      assert.equal(plain.quantile, null);
      await refused(plain.bartPredictForTestData(X, Y), /for quantile models/);
    });
  });
}
