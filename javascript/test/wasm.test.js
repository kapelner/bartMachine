// The WebAssembly build, which is made for browsers, run here in Node. It is skipped if wasm/ was not built (npm run build:wasm).
import assert from "node:assert/strict";
import { existsSync } from "node:fs";
import { test } from "node:test";

import { BACKGROUND_CAUSAL, BACKGROUND_KINDS, backgroundCv } from "./background_kinds.js";
import { plotSuite } from "./plots.js";
import { suite } from "./suite.js";
import { wrapperSuite } from "./wrappers.js";
import { multiclassSuite } from "./multiclass.js";
import { diagnosticsSuite } from "./diagnostics.js";
import { studiesSuite } from "./studies.js";
import { extendedSuite } from "./extended.js";
import { posteriorSummarySuite } from "./posterior_summary.js";
import { quantileSuite } from "./quantile.js";
import { checksSuite } from "./checks.js";
import { nonparametricErrorsSuite } from "./nonparametric_errors.js";
import { ordinalSuite } from "./ordinal.js";
import { logLinearSuite } from "./log_linear.js";
import { modelChecksSuite } from "./model_checks.js";
import { addedColumnsSuite } from "./added_columns.js";

if (existsSync(new URL("../wasm/bartmachine.mjs", import.meta.url))) {
  const bart = await import("../lib/browser.js");
  suite("wasm", bart, { threaded: false });
  plotSuite("wasm", bart, { files: false });
  wrapperSuite("wasm", bart, { threaded: false });
  multiclassSuite("wasm", bart, { threaded: false });
  diagnosticsSuite("wasm", bart, { threaded: false });
  studiesSuite("wasm", bart, { threaded: false });
  extendedSuite("wasm", bart, { threaded: false });
  quantileSuite("wasm", bart, { threaded: false });
  posteriorSummarySuite("wasm", bart);
  checksSuite("wasm", bart);
  ordinalSuite("wasm", bart);
  nonparametricErrorsSuite("wasm", bart, { threaded: false });
  logLinearSuite("wasm", bart);
  test("wasm: no models in the background, as there are no threads", async () => {
    const refusal = { name: "BartError", code: "FAILED", message: /Web Worker/ };
    await assert.rejects(bart.bartMachine([[1], [2]], [1, 2], { wait: false }), refusal);
    await assert.rejects(bart.bartMachineExtended([[1], [2]], [1, 2], { heteroskedastic: true, wait: false }), refusal);
    await assert.rejects(bart.bartMachineOrdinal([[1], [2], [3]], [1, 2, 3], [1, 2, 3], { wait: false }), refusal);
    for (const make of Object.values({ ...BACKGROUND_KINDS, ...BACKGROUND_CAUSAL })) await assert.rejects(make(bart, { wait: false }), refusal);
    await assert.rejects(backgroundCv(bart, [1, 2], { wait: false }), refusal);
    for (const make of Object.values(BACKGROUND_KINDS)) assert.equal((await make(bart, { numSamples: 5, wait: true })).numSamples, 5);
  });
  modelChecksSuite("wasm", bart, { threaded: false });
  addedColumnsSuite("wasm", bart, { threaded: false });
} else {
  test("wasm", { skip: "wasm/ was not built" }, () => {});
}
