// Models that are built in the background (wait: false, BartMachineBuild), by the addon; background_kinds.js has those of several forests and the
// cross-validations. WebAssembly refuses it: see wasm.test.js
import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { setTimeout as sleep } from "node:timers/promises";

import { SMALL } from "./helper.js";

const LONG = 2_000_000; // far more samples than any test waits for
const part = (by) => Array.from({ length: 120 }, (_, i) => ((i + 1) * by) % 1);
const X = { a: part(0.6180339887), b: part(0.7548776662) };
const NOISE = part(0.569840291);
const Y = X.a.map((a, i) => 1 + 5 * a + NOISE[i]);
const LEVELS = ["low", "mid", "high"];
const ORDINAL = Y.map((v) => (v < 3 ? "low" : v < 5 ? "mid" : "high"));

export function backgroundSuite(name, bart) {
  const fit = (options = {}, y = Y) => bart.bartMachine(X, y, { ...SMALL, ...options });
  const extended = (options) => bart.bartMachineExtended(X, Y, { ...SMALL, ...options });
  const bytes = (model) => Buffer.from(model.toBytes());
  const refused = (call, part_) => assert.rejects(call, (e) => e.message.includes(part_) || assert.fail(e.message));
  async function untilSamples(build) {
    const end = performance.now() + 60000;
    while (build.bartMachineProgress({ convergence: false }).numSamplesCompleted < 5 && performance.now() < end) await sleep(10);
    return build.bartMachineProgress();
  }
  function printed(call) {
    const lines = [], { log } = console;
    console.log = (...values) => lines.push(values.join(" "));
    try {
      call();
    } finally {
      console.log = log;
    }
    return lines.join("\n");
  }

  describe(`${name}: models built in the background`, () => {
    const makes = {
      regression: (o) => fit(o), thin: (o) => fit({ thin: 2, ...o }), classes: (o) => fit(o, Y.map((v) => (v > 4 ? "high" : "low"))), quantile: (o) => fit({ quantile: 0.8, ...o }),
      log: (o) => fit({ responseTransform: "log", ...o }), nonparametric: (o) => fit({ nonparametricErrors: true, ...o }), heteroskedastic: (o) => extended({ heteroskedastic: true, ...o }),
      linear: (o) => extended({ linearCovariates: ["b"], ...o }), censored: (o) => extended({ censored: Y.map((v) => v > 5), ...o }),
      ordinal: (o) => bart.bartMachineOrdinal(X, ORDINAL, LEVELS, { ...SMALL, ...o }),
    };
    for (const [kind, make] of Object.entries(makes)) {
      test(`${kind}: the model of a fit that waits`, async () => {
        const build = await make({ wait: false });
        assert.ok(build instanceof bart.BartMachineBuild);
        const [model, again] = await Promise.all([build.bartMachineWait(), build.bartMachineWait()]), waited = await make({ wait: true });
        assert.equal(model, again);
        assert.equal(model.constructor, waited.constructor);
        assert.ok(bytes(model).equals(bytes(waited)));
        assert.deepEqual(model.classes, waited.classes);
        const { progress, numSamplesCompleted, done, stopped, failed, timeRemainingEstimate } = build.bartMachineProgress();
        assert.deepEqual([progress, numSamplesCompleted, done, stopped, failed, timeRemainingEstimate], [1, 40, true, false, false, null]);
      });
    }
    for (const options of [{}, { thin: 3 }, { heteroskedastic: true }]) {
      test(`a stopped model is that of a shorter run: ${JSON.stringify(options)}`, async () => {
        const make = (o) => (options.heteroskedastic ? extended : fit)({ ...options, numChains: 1, ...o });
        const build = await make({ numSamples: LONG, wait: false }), now = await untilSamples(build);
        assert.ok(!now.done && !now.stopped && now.progress > 0 && now.progress < 1 && now.timeRemainingEstimate > 0 && now.numIterations > LONG);
        assert.deepEqual([now.iterations.length, now.numSamples], [1, LONG]);
        assert.equal(build.bartMachineStop(), build);
        const model = await build.bartMachineWait();
        assert.ok(model.numSamples >= 5 && model.numSamples < LONG);
        assert.ok(bytes(model).equals(bytes(await make({ numSamples: model.numSamples }))));
        assert.ok(build.bartMachineProgress().stopped);
      });
    }
    test("what is printed", async () => {
      const build = await fit({ numSamples: LONG, wait: false });
      await untilSamples(build);
      assert.match(printed(() => build.bartMachineProgress({ verbose: true })), /draws after the burn-in/);
      assert.match(String(build), /bart_machine_wait\(\) returns the model/);
      assert.match(printed(() => build.bartMachineStop({ verbose: true })), /^Stopping/);
      await build.bartMachineWait();
      assert.match(printed(() => build.bartMachineStop({ verbose: true })), /^Nothing to stop/);
    });
    for (const [kind, quantity] of [["regression", "sigsq"], ["linear", "sigsq"], ["classes", "numLeaves"], ["heteroskedastic", "numLeaves"], ["ordinal", "numLeaves"]]) {
      test(`${kind}: a build that is watched is that of a fit`, async () => {
        const build = await makes[kind]({ numSamples: 300, numChains: 2, wait: false }), seen = [];
        const last = await build.bartMachineWatch({ timeDelayInSeconds: 0.1, onPlot: (now) => void seen.push(now) }); // it may have ended before the first look
        assert.deepEqual([last.done, last.failed, last.numSamplesCompleted], [true, false, 300]);
        assert.ok(seen.length >= 1 && seen.at(-1) === last && seen.every((now) => now.figure instanceof bart.Figure));
        assert.deepEqual(Object.keys(last.draws), quantity === "sigsq" ? ["chain", "iteration", "sigsq", "numLeaves"] : ["chain", "iteration", "numLeaves"]);
        assert.equal(last.draws.chain.length, 2 * (last.numIterations + 1));
        const [{ panels: [panel] }] = last.figure.description;
        assert.equal(panel.title, quantity === "sigsq" ? "Sigsq by MCMC Iteration" : "Number of Leaves by MCMC Iteration");
        assert.deepEqual(panel.layers[0].y, Array.from(last.draws[quantity].slice(0, last.numIterations + 1)));
        assert.equal(Buffer.from(last.figure.png()).subarray(1, 4).toString(), "PNG");
        assert.ok(bytes(await build.bartMachineWait()).equals(bytes(await makes[kind]({ numSamples: 300, numChains: 2 }))));
        assert.ok((await build.bartMachineWatch()).done); // after the end: one look, whatever the delay
      });
    }
    test("watching a build that runs", async () => {
      const build = await fit({ numSamples: LONG, wait: false }), once = { timeDelayInSeconds: null };
      await untilSamples(build);
      let calls = 0, ticks = 0;
      const timer = setInterval(() => ticks++, 5);
      const now = await build.bartMachineWatch({ ...once, onPlot: () => calls++ });
      assert.ok(calls === 1 && !now.done && now.draws.iteration.length > 20 && now.convergence !== null);
      assert.equal(build.bartMachineProgress().draws, undefined);
      const early = await build.bartMachineWatch({ timeDelayInSeconds: 0.1, onPlot: async () => ++calls < 4 }); // false ends the watching
      clearInterval(timer);
      assert.ok(calls === 4 && !early.done && ticks > 0); // JavaScript was free
      await assert.rejects(build.bartMachineWatch({ onPlot: () => { throw new Error("enough"); } }), /enough/);
      await assert.rejects(build.bartMachineWatch({ signal: AbortSignal.timeout(200) }), { name: "TimeoutError" });
      const after = build.bartMachineProgress();
      assert.ok(!after.done && !after.stopped); // and not the build
      const small = await fit({ wait: false }); // not the long one: after a stop the convergence is that of all its draws, which takes long
      const model = await small.bartMachineWait(), { draws } = await small.bartMachineWatch(once);
      assert.deepEqual(Array.from(draws.sigsq), Array.from(model.samplerRecord().sigsqs.data));
      for (const wrong of [0, 0.05, -1, Infinity, NaN, "5"]) await refused(build.bartMachineWatch({ timeDelayInSeconds: wrong }), "timeDelayInSeconds");
      await assert.rejects(build.bartMachineWatch({ onPlot: 5 }), TypeError);
      const several = await fit({ wait: false }, ORDINAL); // of three classes, so of several forests
      await assert.rejects(several.bartMachineWatch(once),
        { name: "BartError", code: "INVALID", message: "There is nothing to plot: this kind of model does not show its draws while it is built." });
      build.free();
      await assert.rejects(build.bartMachineWatch(once), /freed/);
    });
    test("stopped in the burn-in there is no model", async () => {
      const build = await fit({ numBurnIn: LONG, wait: false });
      await assert.rejects(build.bartMachineStop().bartMachineWait(), { name: "BartError", code: "FAILED", message: /burn-in/ });
    });
    test("waiting, freeing and refusals", async () => {
      const build = await fit({ numSamples: LONG, wait: false });
      await assert.rejects(build.bartMachineWait({ signal: AbortSignal.timeout(50) }), { name: "TimeoutError" });
      assert.ok(!build.bartMachineProgress().done);
      build.free();
      assert.throws(() => build.bartMachineProgress(), /freed/);
      for (let i = 0; i < 5; i++) await fit({ numSamples: LONG, wait: false }); // nothing refers to these, and the program ends
      await refused(fit({ wait: false, onProgress: () => true }), "onProgress");
      await refused(fit({ wait: false, signal: AbortSignal.timeout(1000) }), "signal");
      await refused(fit({ wait: 0 }), "wait must be a boolean");
      await refused(fit({ wait: false, numTrees: 0 }), "num_trees");
      assert.ok((await fit({ wait: true }, ORDINAL)) instanceof bart.MulticlassModel);
    });
  });
}
