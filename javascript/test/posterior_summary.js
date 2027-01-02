// summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R): every number exactly, and R's two warnings.
// For the addon and for WebAssembly: posteriorSummarySuite(name, api)
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE, reference } from "./helper.js";
import { same, valuesFile } from "./diagnostics.js";
import { OF, OPTIONS, X } from "./extended.js";
import { listen, refused } from "./studies.js";

const WANT = valuesFile(join(REFERENCE, "posterior_summary", "numbers.txt"));
const WARNINGS = readFileSync(join(REFERENCE, "posterior_summary", "warnings.txt"), "utf8").trim().split("\n");
const VIA = ["mean", "median", "mode"], ERRORS = ["L1_err", "L2_err", "rmse"], NO = /is for regression: the predictions of this model are the posterior means of class probabilities/;
const MODELS = { upper: "quantile/upper.bart", heteroskedastic: "extended/heteroskedastic.bart", of_log: "extended/of_log.bart", unreliable: "posterior_summary/unreliable.bart" };

export function posteriorSummarySuite(name, bart) {
  describe(`${name}: summarizePosteriorVia is R's`, () => {
    const load = (file) => bart.fromBytes(new Uint8Array(readFileSync(join(REFERENCE, file))));
    test("a plain model", async () => {
      const { x, y } = reference("regression"), model = load("regression/model.bart");
      for (const via of VIA) {
        same(await model.predict(x, { summarizePosteriorVia: via }), WANT[`regression.${via}`], via);
        const found = await model.bartPredictForTestData(x, [...y].reverse(), { summarizePosteriorVia: via });
        for (const what of ERRORS) same([found[what]], WANT[`test.${via}.${what}`], what);
      }
      await refused(model.predict(x, { summarizePosteriorVia: "average" }), /must be one of/);
    });

    test("models with additions", async () => {
      for (const [model, file] of Object.entries(MODELS)) {
        const m = load(file);
        for (const via of VIA) {
          const { value: r, warned } = await listen(() => m.predict(X, { summarizePosteriorVia: via, verbose: true }));
          same(r.y_hat, WANT[`${model}.${via}`], `${model} ${via}`);
          same(r.mean, WANT[`${model}.mean`], model);
          assert.deepEqual(warned.map((text) => text.trim()), model === "unreliable" && via === "mean" ? [WARNINGS[0]] : []);
          if (warned.length) same(r.unreliable_means, WANT.unreliable_means, "unreliable_means");
          if (model !== "upper") continue;
          const found = await m.bartPredictForTestData(X, [...OF.y].reverse(), { summarizePosteriorVia: via });
          for (const what of ["check_loss", "PseudoR1", "share_below"]) same([found[what]], WANT[`test_upper.${via}.${what}`], what);
        }
        if (model !== "of_log" && model !== "unreliable") continue;
        const given = { newData: X, newY: OF.time }, warning = model === "unreliable" ? [WARNINGS[0]] : []; // the held-out RMSE is that of the means
        const { value: s, warned } = await listen(async () => m.summaryValues({ ...given, verbose: true }));
        assert.deepEqual([s.unreliable_means, warned.map((text) => text.trim())], [model === "unreliable" ? WANT.unreliable_means[0] : 0, warning]);
        assert.deepEqual((await listen(async () => m.summary({ ...given, verbose: true }))).warned.map((text) => text.trim()), warning);
        assert.deepEqual((await listen(async () => m.summary(given))).warned, []);
      }
      await refused(load("extended/ordinal.bart").predict(X, { summarizePosteriorVia: "mode" }), NO);
    });

    test("kFoldCv", async () => {
      const foldsVec = OF.y.map((_, i) => i % 3), noise = { heteroskedastic: true, numVarianceTrees: 5 }, log = { responseTransform: "log" };
      const cases = { cv: [OF.y, {}], cv_hetero: [OF.y, noise], cv_log: [OF.time, log], cv_unreliable: [OF.time, { ...log, ...noise, variancePriorSd: 10 }] };
      for (const [model, [y, given]] of Object.entries(cases)) {
        for (const via of VIA) {
          const options = { ...OPTIONS, ...given, kFolds: 3, foldsVec, summarizePosteriorVia: via, verbose: true };
          const { value: cv, warned } = await listen(() => bart.kFoldCv(X, y, {}, options));
          same(cv.predictions.data, WANT[`${model}.${via}.y_hat`], `${model} ${via}`);
          for (const what of [...ERRORS, "PseudoRsq"]) same(cv.errors[what], WANT[`${model}.${via}.${what}`], `${model} ${via} ${what}`);
          assert.deepEqual(warned.map((text) => text.trim()), model === "cv_unreliable" && via === "mean" ? [WARNINGS[1]] : []);
          const counts = via === "mean" ? { cv_log: [0], cv_unreliable: WANT.cv_unreliable_means }[model] ?? null : null;
          assert.deepEqual(cv.unreliableMeans && [...cv.unreliableMeans], counts && [...counts]);
        }
      }
      await refused(bart.kFoldCv(X, OF.event.map(String), {}, { ...OPTIONS, summarizePosteriorVia: "median" }), NO);
    });
  });
}
