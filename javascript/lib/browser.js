// The package in a browser (or anywhere else without the addon): WebAssembly with one thread. A call works on the thread that makes it and blocks it until it is done, so
// call from a Web Worker to keep a page alive; ending that worker is also how a fit is stopped from outside (see examples/browser).
import createModule from "../wasm/bartmachine.mjs";
import { createWasmApi } from "./wasm.js";

const api = createWasmApi(await createModule(), {
  numThreads: () => 1,
  async read(url) {
    const answer = await fetch(url);
    if (!answer.ok) throw new Error(`${url}: ${answer.status} ${answer.statusText}`);
    return new Uint8Array(await answer.arrayBuffer());
  },
  async write() {
    throw new Error("a browser has no files to write: use toBytes(), with a Blob for a download");
  },
});

export const {
  BartError, Matrix, BartMachine, Figure, plots, defaultOptions, engineVersion, buildInfo, fit, load, fromBytes, crossValidate, fitCv, permutationTest, selectVariables,
  selectVariablesCv,
  varImportance, interactions, rmseByNumTrees, WrapperModel, CausalModel, SurvivalModel, RecurrentModel, HurdleModel, fitCausal, fitSurvival,
  fitCompetingRisks, fitRecurrent, fitHurdle, MulticlassModel, fitMulticlass,
  regressionErrors, classificationErrors, averagePrediction, fitArray, ConvergenceDiagnostics, olsResiduals, linearityTest, modelMatrix,
  ExtendedModel, fitExtended, fitOrdinal, BcfModel, fitBcf,
} = api;
export default api;
