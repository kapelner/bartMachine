// Models with nonparametric errors against what R gives (bindings/reference/dpm, make_dpm_reference.R): the bytes of the files, every number exactly, and R's texts
// (with 2 threads, the build time masked). For the addon and for WebAssembly: nonparametricErrorsSuite(name, api, what differs)
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { first, same, valuesFile } from "./diagnostics.js";
import { FOLDER as REFERENCE } from "./helper.js";
import { OF, OPTIONS, X } from "./extended.js";
import { refused } from "./studies.js";

const FOLDER = join(REFERENCE, "dpm");
const Y = OF.y;
const MISSING = { ...X, x2: X.x2.map((v, i) => (i % 7 === 2 ? NaN : v)) };
const MODELS = {
  plain: [X, {}],
  linear: [X, { linearCovariates: "x2", errorPrior: { nu: 5, q: 0.9, meanScale: 5, concentration: 0.7 } }],
  missing: [MISSING, { useMissingData: true, errorPrior: { maxClusters: 20, power: 0 } }],
  mean: [X, { sSqY: "var" }],
};
const TEXTS = Object.fromEntries(
  readFileSync(join(FOLDER, "messages.txt"), "utf8").split(/^== /m).slice(1).map((part) => [part.slice(0, part.indexOf("\n")), part.slice(part.indexOf("\n") + 1)]),
);
const sameText = (name, text) => assert.equal(text.replace(/built in [0-9.e-]+ secs on [0-9]+ cores?,/, "built in <time> secs on 2 cores,").trimEnd(), TEXTS[name].trimEnd(), name);

export function nonparametricErrorsSuite(name, bart, { threaded }) {
  describe(`${name}: models with nonparametric errors are R's`, () => {
    for (const [model, [x, options]] of Object.entries(MODELS)) {
      test(model, async () => {
        const file = readFileSync(join(FOLDER, `${model}.bart`)), want = valuesFile(join(FOLDER, `${model}.txt`));
        const given = { nonparametricErrors: true, ...OPTIONS, ...options };
        const fitted = await (options.linearCovariates ? bart.bartMachineExtended : bart.bartMachine)(x, Y, { ...given, numThreads: 2 });
        assert.ok(fitted instanceof bart.ExtendedModel && Buffer.from(fitted.toBytes()).equals(file));
        if (threaded) assert.ok(Buffer.from((await bart.bartMachineExtended(x, Y, { ...given, numThreads: 1 })).toBytes()).equals(file));
        const loaded = bart.fromBytes(new Uint8Array(file));
        assert.ok(loaded instanceof bart.ExtendedModel && Buffer.from(loaded.toBytes()).equals(file));
        for (const [m, state] of [[fitted, "fit"], [loaded, "loaded"]]) {
          assert.deepEqual([m.kind, m.nonparametricErrors, m.heteroskedastic], ["nonparametric_errors", true, false]);
          const rows = first(x, 9);
          let got = await m.predict(rows, { keepDraws: true, numThreads: 2 });
          for (const key of ["mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper"]) same(got[key], want[key], key);
          got = await m.predict(rows, { confLevel: 0.8 });
          for (const key of ["lower", "upper"]) same(got[`prediction_${key}`], want[`prediction_80_${key}`], key);
          let errors = await m.getErrorDensity();
          assert.deepEqual(Object.keys(errors), ["grid", "density", "intervals", "density_posterior_samples", "num_clusters", "concentration"]);
          assert.deepEqual([errors.intervals, errors.density_posterior_samples].map((m) => [m.rows, m.columns]), [[201, 2], [201, 100]]);
          for (const key of ["grid", "density", "intervals", "num_clusters", "concentration"]) same(errors[key], want[`density.${key}`], key);
          errors = await m.getErrorDensity({ grid: [-1, -0.5, 0, 0.5, 1], confLevel: 0.8, numThreads: 1 });
          for (const key of ["density", "intervals", "density_posterior_samples"]) same(errors[key], want[`density_at.${key}`], key);
          same(m.trees().getSigsqs(), want.sigsqs, "sigsqs");
          if (options.linearCovariates) same(m.getLinearPart().beta, want.beta, "beta");
          sameText(`${model}.${state}`, m.summary());
          const heldOut = m.summaryValues({ newData: x, newY: [...Y].reverse() });
          for (const key of ["held_out_n", "held_out_rmse", "held_out_coverage"]) same([heldOut[key]], want[`errors.${key}`], key);
        }
        if (model === "plain") sameText("plain.held_out", fitted.summary({ newData: x, newY: [...Y].reverse() }));
        const values = fitted.summaryValues();
        assert.ok(!("normality_p_val" in values));
        for (const key of ["sigsq_mean", "num_clusters_mean", "rmse", "rhat"]) same([values[key]], want[`summary.${key}`], key);
        assert.ok(Math.abs(values.zero_mean_p_val - want["summary.zero_mean_p_val"][0]) < 1e-9); // R's own t-test
        sameText(`${model}.convergence`, (await fitted.bartMachineConvergenceDiagnostics(x)).text());
        await refused((async () => fitted.checkAssumptionErrorNormality({ plot: false }))(), /does not assume normal errors/);
      });
    }

    test("what is refused", async () => {
      const refuses = (options, pattern, { y = Y, fit = bart.bartMachineExtended, type } = {}) =>
        refused((async () => fit(X, y, { nonparametricErrors: true, ...OPTIONS, ...options }))(), pattern, type);
      await refuses({ heteroskedastic: true }, /heteroskedastic/);
      await refuses({ randomIntercepts: "g" }, /random_intercepts/);
      await refuses({ censored: Y.map((v) => v > 1) }, /censored/);
      await refuses({ responseTransform: "log" }, /response_transform/, { y: Y.map(Math.exp) });
      await refuses({ numWarmStart: 2 }, /num_warm_start/);
      await refuses({}, /numeric response/, { y: Y.map((v) => (v > 1 ? "a" : "b")), fit: bart.bartMachine });
      await refuses({ errorPrior: { nu: 2 } }, /above 2/);
      await refuses({ errorPrior: { df: 2 } }, /it has df/);
      await refuses({ errorPrior: 3 }, /must be an object/, { type: TypeError });
      await refuses({ nonparametricErrors: false, errorPrior: { nu: 5 } }, /only used with/, { fit: bart.bartMachine });
      for (const fit of [(x, y, { numTrees, ...o }) => bart.bartMachineCV(x, y, o), bart.covImportanceTest, (x, y, o) => bart.kFoldCv(x, y, {}, o), (x, y, o) => bart.investigateVarImportance(x, y, o)]) {
        await refuses({}, /nonparametric_errors/, { fit });
      }
      await refuses({}, /nonparametricErrors/, { fit: (x, y, o) => bart.bartMachineArr(x, y, 2, o) });
      const other = bart.fromBytes(new Uint8Array(readFileSync(join(REFERENCE, "extended", "heteroskedastic.bart"))));
      assert.equal(other.nonparametricErrors, false);
      await refused(other.getErrorDensity(), /not built with nonparametric_errors/);
      const model = bart.fromBytes(new Uint8Array(readFileSync(join(FOLDER, "plain.bart"))));
      await refused(model.getErrorDensity({ grid: [] }), /grid/);
      await refused(model.getErrorDensity({ confLevel: 1 }), /conf_level/);
    });
  });
}
