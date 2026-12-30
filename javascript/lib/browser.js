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
  BartError, Matrix, BartMachine, Figure, plots, defaultOptions, engineVersion, bartMachineBuildInfo, setBartMachineGpu, bartMachineGpuStatus, bartMachineGpuDevices, bartMachine, bartMachineLoad, fromBytes, kFoldCv, bartMachineCV, covImportanceTest, varSelectionByPermute,
  varSelectionByPermuteCv,
  investigateVarImportance, interactionInvestigator, rmseByNumTrees, WrapperModel, CausalModel, SurvivalModel, RecurrentModel, HurdleModel, CountModel, bartMachineCausal, bartMachineSurvival,
  bartMachineCompetingRisks, bartMachineRecurrent, bartMachineHurdle, bartMachineCount, MulticlassModel, bartMachineMulticlass,
  regressionErrors, classificationErrors, predictBartMachineArr, bartMachineArr, ConvergenceDiagnostics, ModelCheck, olsResiduals, linearityTest, dummifyData,
  ExtendedModel, bartMachineExtended, bartMachineOrdinal, BcfModel, bartMachineBcf, BartMachineBuild,
} = api;
export default api;
