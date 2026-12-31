// The package in Node: the compiled addon, whose long calls run on a thread of Node's pool
import { readFile, writeFile } from "node:fs/promises";
import { createRequire } from "node:module";
import { availableParallelism } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

import { createApi } from "./api.js";

const require = createRequire(import.meta.url);
const core = require("node-gyp-build")(join(dirname(fileURLToPath(import.meta.url)), ".."));

const api = createApi(core, {
  numThreads: availableParallelism,
  read: (path) => readFile(path),
  write: (path, bytes) => writeFile(path, bytes),
  files: true,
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
