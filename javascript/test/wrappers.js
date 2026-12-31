// The models built on the existing fits against bindings/reference/wrappers, for the addon and for WebAssembly: fitted with its data and settings they
// give the bytes of <kind>.bart, and loaded they give every number of <kind>_predictions.txt exactly.
import assert from "node:assert/strict";
import { mkdtempSync, readFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER as REFERENCE, typed } from "./helper.js";

const FOLDER = join(REFERENCE, "wrappers");
const KINDS = ["causal", "survival", "competing_risks", "recurrent", "hurdle"];

function csv(path) {
  const [header, ...rows] = readFileSync(path, "utf8").trimEnd().split("\n").map((line) => line.split(","));
  return Object.fromEntries(header.map((name, j) => [name, rows.map((row) => row[j])]));
}
const DATA = csv(join(FOLDER, "data.csv"));
const N = DATA.x1.length;
const X = { x1: DATA.x1.map(Number), x2: DATA.x2.map(Number), g: DATA.g };
const numbers = (name) => DATA[name].map(Number);
// options.txt: name=value per line; a note in parentheses says which kinds a line is for
const COMMON = {}, EVENTS = {};
const camel = (name) => name.replace(/_([a-z])/g, (_, c) => c.toUpperCase());
for (const line of readFileSync(join(FOLDER, "options.txt"), "utf8").trim().split("\n")) {
  const [assignment, ...note] = line.split(" ");
  const [name, value] = assignment.split("=");
  (note.length > 0 ? EVENTS : COMMON)[camel(name)] = Number(value);
}
Object.assign(COMMON, typed(COMMON));
const HISTORIES = Array.from({ length: N }, () => []);
{
  const t = csv(join(FOLDER, "event_times.csv"));
  t.subject.forEach((s, i) => HISTORIES[Number(s) - 1].push(Number(t.time[i])));
}
const rows = (from, to) => Object.fromEntries(Object.entries(X).map(([k, v]) => [k, v.slice(from, to)]));
const same = (a, b) => Buffer.from(a).equals(Buffer.from(b));

// <what>.<name> -> its numbers; Number() reads every shortest form exactly, and "inf" is infinity
function expected(kind) {
  return Object.fromEntries(readFileSync(join(FOLDER, `${kind}_predictions.txt`), "utf8").trim().split("\n").map((line) => {
    const [label, ...values] = line.split(" ");
    const numbers = values.map((v) => (v === "inf" ? Infinity : Number(v)));
    // the reference files hold record_time as the C interface gives it, from 1; the package gives it from 0
    return [label, label.endsWith(".record_time") ? numbers.map((v) => v - 1) : numbers];
  }));
}

export function wrapperSuite(name, bart, { threaded }) {
  const many = threaded ? 4 : 1;
  function fit(kind, extra = {}) {
    const options = { ...COMMON, numThreads: 1, ...extra };
    switch (kind) {
      case "causal": return bart.bartMachineCausal(X, numbers("treatment"), numbers("y"), options);
      case "survival": return bart.bartMachineSurvival(X, numbers("time"), numbers("event"), { ...EVENTS, ...options });
      case "competing_risks": return bart.bartMachineCompetingRisks(X, numbers("time"), numbers("cause"), { ...EVENTS, ...options });
      case "recurrent": return bart.bartMachineRecurrent(X, HISTORIES, numbers("end_time"), options);
      default: return bart.bartMachineHurdle(X, numbers("y_hurdle"), options);
    }
  }
  async function predictions(model, kind, numThreads = 1) {
    const first = rows(0, 10), o = { confLevel: 0.95, numThreads };
    switch (kind) {
      case "causal": return { effects: await model.predict(first, o) };
      case "survival":
      case "competing_risks": return { curves: await model.predict(first, o), hazard_ratio: await model.bartMachineHazardRatio(first, rows(10, 20), { ...o, event: 1 }) };
      case "recurrent": return { recurrent: await model.predict(first, HISTORIES.slice(0, 10), numbers("end_time").slice(0, 10), o) };
      default: return { hurdle: await model.predict(first, o) };
    }
  }
  // column-major, as the C interface orders the numbers: the data of a Matrix
  const labelled = (all) =>
    Object.fromEntries(Object.entries(all).flatMap(([label, r]) => Object.entries(r).map(([k, v]) => [`${label}.${k}`, Array.from(v instanceof bart.Matrix ? v.data : v)])));

  describe(`${name}: the models built on the fits`, () => {
    test("sparse is off by default for causal effects only", async () => {
      const bytes = async (kind, sparse) => (await fit(kind, { sparse })).toBytes(); // undefined: not given
      const file = (kind) => readFileSync(join(FOLDER, `${kind}.bart`));
      assert.equal(bart.defaultOptions().sparse, -1);
      const causal = await bytes("causal"), hurdle = await bytes("hurdle");
      assert.ok(same(causal, await bytes("causal", false)) && same(causal, await bytes("causal", -1)));
      assert.ok(same(await bytes("causal", true), file("causal")) && !same(causal, file("causal")));
      assert.ok(same(hurdle, file("hurdle")) && same(hurdle, await bytes("hurdle", true)) && !same(hurdle, await bytes("hurdle", false)));
      await assert.rejects(async () => fit("causal", { sparse: 2 }), /sparse/);
    });
    for (const kind of KINDS) {
      const reference = readFileSync(join(FOLDER, `${kind}.bart`));
      test(`fitting ${kind} gives the bytes of the reference with 1 and ${many} threads`, async () => {
        for (const numThreads of [1, many]) {
          const model = await fit(kind, { numThreads });
          assert.equal(model.kind, kind);
          assert.ok(same(model.toBytes(), reference), `${numThreads} threads`);
        }
      });
      test(`loading ${kind} gives every number of the reference`, async () => {
        const model = bart.fromBytes(new Uint8Array(reference));
        assert.equal(model.kind, kind);
        assert.deepEqual(model.fitResults(), {});
        const want = expected(kind);
        const got = labelled(await predictions(model, kind));
        assert.deepEqual(Object.keys(got), Object.keys(want));
        for (const key of Object.keys(want)) assert.deepEqual(got[key], want[key], key); // exact: no tolerance
        assert.deepEqual(labelled(await predictions(model, kind, many)), got);
      });
      test(`the printed summary of ${kind} is R's`, async () => {
        const file = (which) => readFileSync(join(FOLDER, `summary_${kind}_${which}.txt`), "utf8");
        assert.equal((await fit(kind)).summary(), file("fit"));
        const loaded = bart.fromBytes(new Uint8Array(reference));
        assert.equal(loaded.summary(), file("loaded"));
        loaded.free();
        assert.throws(() => loaded.summary(), /freed/);
      });
      test(`what a ${kind} model holds`, async () => {
        const model = await fit(kind);
        const roles = { causal: ["outcome", "propensity"], survival: ["event_1"], competing_risks: ["event_1", "event_2"], recurrent: ["intensity"], hurdle: ["zero", "positive"] }[kind];
        assert.deepEqual([...model.roles], roles);
        assert.deepEqual(model.numTrees, Object.fromEntries(roles.map((r) => [r, 10])));
        assert.equal(model.numSamples, 100);
        assert.deepEqual(model.columns.map((c) => [c.name, c.levels]), [["x1", null], ["x2", null], ["g", ["a", "b", "c"]]]);
        assert.deepEqual([...model.features], ["x1", "x2", "g_a", "g_b", "g_c"]);
        assert.equal(model.confLevel, 0.95);
        assert.equal(model.useMissingData, false);
        const results = model.fitResults();
        if (kind === "causal") {
          assert.deepEqual([results.cate_draws.rows, results.cate_draws.columns], [N, 100]);
          assert.deepEqual(model.estimates().estimand, ["ATE", "ATT", "ATC"]);
          assert.ok("propensity" in results);
        } else if (kind === "hurdle") {
          assert.deepEqual(results, {});
        } else {
          assert.ok("record_y" in results);
          assert.equal(results.record_time[0], 0); // the first record of the first subject is at times[0]
        }
        assert.match(Object.prototype.toString.call(model), new RegExp(kind));
        model.free();
        assert.throws(() => model.toBytes(), /freed/);
        assert.throws(() => model.summaryValues(), /freed/);
      });
    }

    test("the package's load dispatches on the kind", async () => {
      const classes = { causal: bart.CausalModel, survival: bart.SurvivalModel, competing_risks: bart.SurvivalModel, recurrent: bart.RecurrentModel, hurdle: bart.HurdleModel };
      for (const [kind, Class] of Object.entries(classes)) assert.ok(bart.fromBytes(new Uint8Array(readFileSync(join(FOLDER, `${kind}.bart`)))) instanceof Class);
      assert.ok(bart.fromBytes(new Uint8Array(readFileSync(join(REFERENCE, "regression", "model.bart")))) instanceof bart.BartMachine);
      assert.throws(() => bart.fromBytes(new Uint8Array(readFileSync(join(FOLDER, "hurdle.bart"))), { classes: ["a", "b"] }), /only a classification/);
    });

    test("refusals", async () => {
      const bytes = (kind) => new Uint8Array(readFileSync(join(FOLDER, `${kind}.bart`)));
      assert.throws(() => bart.CausalModel.fromBytes(bytes("survival")), /survival model, not a causal/);
      assert.throws(() => bart.HurdleModel.fromBytes(new Uint8Array(readFileSync(join(REFERENCE, "regression", "model.bart")))), (e) => e.code === "INVALID");
      const holes = { ...X, x1: [NaN, ...X.x1.slice(1)] };
      await assert.rejects(bart.bartMachineHurdle(holes, numbers("y_hurdle"), { ...COMMON, numThreads: 1 }), /missing/);
      const hurdle = bart.fromBytes(bytes("hurdle"));
      await assert.rejects(hurdle.predict({ x1: [null], x2: [0.5], g: ["a"] }), /missing/);
      await assert.rejects(bart.bartMachineHurdle(X, numbers("y_hurdle"), { numTree: 10 }), /no option/);
      await assert.rejects(bart.bartMachineHurdle(X, numbers("y_hurdle"), { factorOrders: 2, ...COMMON, numThreads: 1 }), /factor_orders/);
      await assert.rejects(bart.bartMachineHurdle(X, numbers("y_hurdle"), { confLevel: 1.5, ...COMMON, numThreads: 1 }), /conf_level/);
      await assert.rejects(bart.bartMachineHurdle(X, numbers("y_hurdle"), { numTimePoints: 4 }), /not an option of this model/);
      await assert.rejects(bart.bartMachineCausal(X, numbers("treatment"), numbers("y"), { overlapRule: "max" }), /overlapRule/);
      await assert.rejects(bart.bartMachineSurvival(X, numbers("time"), numbers("cause")), /bartMachineCompetingRisks/);
      await assert.rejects(bart.bartMachineCompetingRisks(X, numbers("time"), numbers("event")), /bartMachineSurvival/);
      await assert.rejects(bart.bartMachineSurvival(X, numbers("time"), numbers("event"), { addedWeights: [1], ...COMMON, numThreads: 1 }), /added_weights/);
      await assert.rejects(bart.bartMachineHurdle(X, numbers("y_hurdle").slice(0, 5)), /per row/);
      await assert.rejects(bart.fromBytes(bytes("causal")).predict(rows(0, 3), { newPropensity: [0.5, 0.5, 0.5] }), /propensity/);
      await assert.rejects(hurdle.predict({ x1: [0.1], g: ["a"] }), /no column/);
    });

    test("options of these models change the model", async () => {
      const base = (await fit("hurdle")).toBytes();
      assert.ok(!same((await fit("hurdle", { logTransform: false })).toBytes(), base));
      assert.ok(same((await fit("hurdle", { logTransform: true })).toBytes(), base));
      assert.deepEqual([...(await fit("causal", { propensity: false })).roles], ["outcome"]);
      const given = await fit("causal", { propensity: new Array(N).fill(0.5), overlapRule: "chisq", excludeFlagged: true });
      const effects = await given.predict(rows(0, 4), { newPropensity: [0.5, 0.5, 0.5, 0.5], confLevel: 0.5 });
      assert.equal(effects.cate_draws.rows, 4);
      const weighted = await fit("survival", { covPriorVec: [1, 1, 1], addedWeights: [2] });
      assert.ok(!same(weighted.toBytes(), readFileSync(join(FOLDER, "survival.bart"))));
      assert.deepEqual(Array.from((await (await fit("survival")).predict(rows(0, 3), { rmstHorizon: 0.5 })).rmst_horizon), [0.5]);
      const alone = await fit("causal", { interactionConstraints: [["x1", "x2", "g", "propensity_score"], ["treatment"]] });
      const cate = alone.fitResults().cate_mean;
      assert.ok(cate.every((v) => Math.abs(v - cate[0]) < 1e-12));
      const draws = await bart.fromBytes(new Uint8Array(readFileSync(join(FOLDER, "hurdle.bart")))).predict(rows(0, 3), { keepDraws: true, seed: 11 });
      assert.deepEqual([draws.predictive_draws.rows, draws.predictive_draws.columns], [3, 100]);
    });

    test("the sparse prior for the covariates only", async () => {
      const file = readFileSync(join(FOLDER, "causal_sparse_covariates_only.bart"));
      for (const numThreads of [1, many]) assert.ok(same((await fit("causal", { numThreads, sparseCovariatesOnly: true })).toBytes(), file));
      assert.deepEqual(labelled(await predictions(bart.fromBytes(new Uint8Array(file)), "causal")), expected("causal_sparse_covariates_only"));
      assert.ok(same((await fit("causal", { sparse: undefined, sparseCovariatesOnly: true })).toBytes(), file)); // sparse need not be given
      assert.ok(same((await fit("causal", { sparseCovariatesOnly: false })).toBytes(), readFileSync(join(FOLDER, "causal.bart"))));
      await assert.rejects(async () => fit("causal", { sparse: false, sparseCovariatesOnly: true }), /cannot be combined with sparse = FALSE/);
      await assert.rejects(async () => fit("causal", { covPriorVec: [1, 1, 1], addedWeights: [1, 1], sparseCovariatesOnly: true }), /of the covariates only/);
      await assert.rejects(async () => fit("hurdle", { sparseCovariatesOnly: true }), /sparseCovariatesOnly is not an option of this model/);
    });

    test("progress and stopping", async () => {
      const shares = [];
      // long enough to report: on a fast machine a short fit ends before its first report
      await fit("hurdle", { numSamples: 20000, onProgress: (share) => { shares.push(share); } });
      assert.ok(shares.length > 0);
      await assert.rejects(fit("survival", { numSamples: 200000, onProgress: () => false }), (e) => e.code === "INTERRUPTED");
      const aborted = new AbortController();
      aborted.abort();
      await assert.rejects(fit("survival", { signal: aborted.signal }), (e) => e.name === "AbortError");
    });

    test("saving and loading a file", async () => {
      const path = join(mkdtempSync(join(tmpdir(), "bart-")), "m.bart");
      const model = await fit("hurdle");
      if (threaded) {
        await model.bartMachineSave(path);
        assert.ok(same(readFileSync(path), readFileSync(join(FOLDER, "hurdle.bart"))));
        assert.ok((await bart.bartMachineLoad(path)) instanceof bart.HurdleModel);
        assert.ok((await bart.bartMachineLoad(path)) instanceof bart.HurdleModel);
      }
    });
  });
}
