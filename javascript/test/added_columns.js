// Covariates that have the name of a column that the model adds, and the imputation of the covariates of a causal forest
import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { listen, refused } from "./studies.js";

const N = 80, rows = Array.from({ length: N }, (_, i) => i);
const A = rows.map((i) => ((37 * i) % N) / N), B = rows.map((i) => ((23 * i) % 79) / 79), G = A.map((a) => (a < 0.4 ? "low" : a < 0.7 ? "mid" : "top"));
const TREATMENT = rows.map((i) => (i % 3 === 0 ? 1 : 0)), Y = rows.map((i) => 2 * A[i] + B[i] + 0.5 * TREATMENT[i] + 0.1 * Math.sin(i));
const TIME = rows.map((i) => 1 + ((7 * i) % 5)), EVENT = rows.map((i) => (i % 4 === 0 ? 0 : 1)), CAUSE = rows.map((i) => i % 3);
const HISTORIES = rows.map((i) => (i % 2 === 0 ? [1, 2 + B[i]] : [])), END = rows.map(() => 4);
const OPTIONS = { numTrees: 5, numBurnIn: 20, numSamples: 30, numChains: 2, seed: 3, numThreads: 1 };

export function addedColumnsSuite(name, bart, { threaded }) {
  const forest = (x, more = {}) => bart.bartMachineBcf(x, TREATMENT, Y, { ...OPTIONS, numEffectTrees: 3, ...more });
  // what fits x, the results that are compared, the name that the model adds
  const KINDS = {
    causal: [(x, o) => bart.bartMachineCausal(x, TREATMENT, Y, { ...OPTIONS, ...o }), async (m, x) => (await m.predict(x)).cate_mean, "treatment"],
    survival: [(x, o) => bart.bartMachineSurvival(x, TIME, EVENT, { ...OPTIONS, ...o }), async (m, x) => (await m.predict(x)).survival_mean.data, "time"],
    competing_risks: [(x, o) => bart.bartMachineCompetingRisks(x, TIME, CAUSE, { ...OPTIONS, ...o }), async (m, x) => (await m.predict(x)).incidence_mean.data, "time"],
    recurrent: [(x, o) => bart.bartMachineRecurrent(x, HISTORIES, END, { ...OPTIONS, ...o }), async (m, x) => (await m.predict(x, HISTORIES, END)).expected_mean, "num_previous"],
    bcf: [forest, async (m, x) => (await m.bcfEffects(x)).cate_mean, "propensity"],
  };

  describe(`${name}: a covariate with the name of a column that the model adds`, () => {
    for (const [kind, [fit, predict, added]] of Object.entries(KINDS)) {
      test(kind, async () => {
        const x = { [added]: A, b: B }, { value: model, warned } = await listen(() => fit(x));
        assert.deepEqual(warned, [`The model adds a column "${added}" of its own, so the covariate "${added}" is called "x_${added}" in the model (its trees and variable importances). `
          + `New data keep the name "${added}".`]);
        assert.deepEqual(model.columns.map((c) => c.name), [added, "b"]);
        const { value: other, warned: none } = await listen(() => fit({ [`x_${added}`]: A, b: B }));
        assert.deepEqual(none, []);
        const want = await predict(other, { [`x_${added}`]: A, b: B });
        assert.deepEqual(await predict(model, x), want);
        const loaded = await listen(() => bart.fromBytes(model.toBytes()));
        assert.deepEqual(loaded.warned, []);
        assert.deepEqual(await predict(loaded.value, x), want);
        if (threaded) {
          const build = await listen(() => fit(x, { wait: false }));
          assert.deepEqual(build.warned, []);
          const waited = await listen(() => build.value.bartMachineWait());
          assert.deepEqual(waited.warned, warned);
          assert.deepEqual(await predict(waited.value, x), want);
        }
      });
    }

    test("in interaction constraints the name is the covariate and the number the added column", async () => {
      const [fit, predict] = KINDS.survival, x = { time: A, b: B }, other = { x_time: A, b: B };
      const { value: model } = await listen(() => fit(x, { interactionConstraints: [["time"], ["b", 2]] }));
      const want = await predict(await fit(other, { interactionConstraints: [["x_time"], ["b", "time"]] }), other);
      assert.deepEqual(await predict(model, x), want);
      await refused(fit(x, { interactionConstraints: [[3]] }), /no column 3/);
    });
  });

  describe(`${name}: a causal forest imputes its covariates`, () => {
    const x = { a: A.map((v, i) => (i % 9 === 0 ? null : v)), b: B, g: G.map((v, i) => (i % 11 === 0 ? null : v)) };
    test("of numbers and factors, also in new rows", async () => {
      const model = await forest(x);
      assert.match(model.summary(), /^missing values imputed: 9 of a, 8 of g$/m);
      const whole = { a: [0.1, 0.9], b: [0.2, 0.3], g: ["low", "top"] }, missing = { a: [null, 0.9], b: [0.2, 0.3], g: ["low", null] };
      for (const data of [whole, missing]) assert.ok((await model.bcfEffects(data)).cate_mean.every(Number.isFinite));
      await refused(model.bcfEffects({ ...whole, b: [null, 0.3] }), /"b" has missing values here and had none/);
      assert.ok((await model.checkCausalAssumptions(x, { plot: false, seed: 1 })).balance.every((row) => Number.isFinite(row.mean_treated)));
      const loaded = bart.fromBytes(model.toBytes());
      assert.deepEqual((await loaded.bcfEffects(whole)).cate_mean, (await model.bcfEffects(whole)).cate_mean);
      await refused(loaded.bcfEffects(missing), /no models to impute them/);
    });
    test("unless it is not to", async () => {
      await refused(forest(x, { impute: false }), /missing/);
      await refused(forest(x, { impute: 1 }), /impute must be a boolean/, TypeError);
      const whole = { a: A, b: B, g: G };
      assert.deepEqual((await forest(whole, { impute: false })).toBytes(), (await forest(whole)).toBytes());
    });
  });
}
