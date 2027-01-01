// Checked by `npm run test:types`: the declarations accept what the guide shows and refuse what is wrong
import bart, { bartMachine, bartMachineLoad, fromBytes, kFoldCv, covImportanceTest, varSelectionByPermute, defaultOptions, Matrix, BartError, type AssumptionCheck, ModelCheck, type BartMachine, type BcfModel, type BuildConvergence, type CausalModel, type CountModel, type ExtendedModel, type HurdleModel, type MulticlassModel, type RecurrentModel, type SurvivalModel, type Results } from "../lib/index.js";

async function uses(): Promise<void> {
  const controller = new AbortController();
  const model: BartMachine = await bartMachine([[1, 2], [3, null]], [1, 2], { numTrees: 10, seed: 1, useMissingData: true, signal: controller.signal, onProgress: (share) => share < 0.5 });
  const classifier = await bartMachine({ age: [1, 2, 3], group: ["a", "b", null] }, ["yes", "no", "yes"], { positiveClass: "yes", sSqY: "var" });
  await bartMachine([{ age: 1, group: "a" }, { age: 2, group: null }], new Float64Array(2));
  const mean: Float64Array = await model.predict(new Matrix(new Float64Array(4), 2, 2), { numThreads: 2 });
  const labels: (string | number | boolean)[] = await classifier.predictClass({ age: [1], group: ["a"] }, { probRuleClass: 0.3 });
  const draws: Matrix = await model.bartMachineGetPosterior([[1, 2]]);
  const ends: number = (await model.calcCredibleIntervals([[1, 2]], { confLevel: 0.9 })).get(0, 1);
  await model.calcPredictionIntervals([[1, 2]], { numDrawsPerRow: 100 });
  const dependence: Matrix = (await model.pdPlot([[1, 2]], "x1", [0, 1], { plot: false })).averages;
  const known: number | undefined = (await model.bartPredictForTestData([[1, 2]], [1])).rmse;
  const counts: Int32Array = model.getVarCountsOverChain().column(0);
  const { rhat, essBulk, essTail } = model.convergence();
  const again = fromBytes(model.toBytes(), { classes: ["no", "yes"] });
  await again.bartMachineSave("model.bart");
  (await bartMachineLoad("model.bart")).free();
  const cv = await kFoldCv([[1], [2]], [1, 2], { k: [1, 2], numTrees: [10] }, { kFolds: 2, foldsVec: [1, 2], seed: 1 });
  const k: number | undefined = cv.points[0].k;
  const paired = await kFoldCv([[1], [2]], [1, 2], [{ nu: 3, q: 0.9 }, { nu: 10, q: 0.75 }], { kFolds: 2 });
  const test = await covImportanceTest([[1], [2]], [1, 2], { covariates: ["x1", 0], numPermutations: 9 });
  const chosen: string[] = (await varSelectionByPermute([[1], [2]], [1, 2], { numTrees: 5, model: { numBurnIn: 10 } })).globalSe;
  const trees: number | null = defaultOptions().numTrees;
  try {
    await bart.bartMachine([[1]], [1]);
  } catch (e) {
    if (e instanceof BartError && e.code === "INVALID") console.log(e.message);
  }
  const figure = await bart.plots.plotYVsYhat(model, [[1, 2]], [1], { intervals: "credible" });
  const image: Uint8ClampedArray = figure.pixels({ width: 400, scale: 2 }).data;
  const file: Uint8Array = bart.plots.plotConvergenceDiagnostics(model, ["sigsqs"]).png();
  const importance = await bart.investigateVarImportance([[1], [2]], [1, 2], { numReplicates: 3, seed: 1 });
  const share: number = importance.mean.x1;
  (await bart.rmseByNumTrees([[1], [2]], [1, 2], [5, 10], { inSample: true })).figure();
  void [dependence, known, image, file, share, test.figure({ title: "a test" }), model.treeDepths().get(0, 0), model.samplerRecord().sigsqs];
  void [mean, labels, draws, ends, counts, rhat, essBulk, essTail, k, test.pValue, chosen, trees, model.columns[0].levels, model.features, model.classes];
}

async function background(): Promise<void> {
  const x = { a: [1, 2, 3], b: [3, 2, 1] };
  const build = await bartMachine(x, [1, 2, 3], { numSamples: 1000, seed: 1, wait: false });
  const { progress, iterations, timeRemainingEstimate }: { progress: number; iterations: number[]; timeRemainingEstimate: number | null } = build.bartMachineProgress({ verbose: true });
  const model: BartMachine = await build.bartMachineStop().bartMachineWait({ signal: AbortSignal.timeout(1000) });
  const watched = await build.bartMachineWatch({ timeDelayInSeconds: null, verbose: true, signal: AbortSignal.timeout(1000), onPlot: async (now) => now.numSamplesCompleted < 10 });
  const drawn: Uint8Array | undefined = watched.figure?.png(), sigsq: Float64Array | undefined = watched.draws.sigsq, leaves: number = watched.draws.numLeaves[0];
  await build.bartMachineWatch();
  void [drawn, sigsq, leaves];
  const kind: string = (await (await bart.bartMachineExtended(x, [1, 2, 3], { heteroskedastic: true, wait: false })).bartMachineWait()).kind;
  const quantile: number | null = (await (await bartMachine(x, [1, 2, 3], { quantile: 0.5, wait: false })).bartMachineWait()).quantile;
  const waited: BartMachine = await bartMachine(x, [1, 2, 3], { wait: true });
  const seen: BuildConvergence | null = build.bartMachineProgress({ convergence: true }).convergence;
  const rhat: number | undefined = seen?.diagnostics.rhat[0], numIterations: number = build.bartMachineProgress().numIterations;
  const y = [0, 1, 1], letters = ["a", "b", "c"];
  const several = await bart.bartMachineCompetingRisks(x, [1, 2, 3], [0, 1, 2], { wait: false }), now = several.bartMachineProgress({ convergence: false });
  const first: number = now.models === null ? now.iterations[0] : now.iterations.get(0, now.models.length - 1) + now.numIterations[0];
  const models: [CausalModel, SurvivalModel, SurvivalModel, RecurrentModel, HurdleModel, CountModel, BcfModel, MulticlassModel] = [
    await (await bart.bartMachineCausal(x, y, y, { wait: false, binary: true })).bartMachineWait(), await (await bart.bartMachineSurvival(x, [1, 2, 3], y, { wait: false })).bartMachineWait(),
    await several.bartMachineWait(), await (await bart.bartMachineRecurrent(x, [[], [1], []], [2, 2, 2], { wait: false })).bartMachineWait(),
    await (await bart.bartMachineHurdle(x, y, { wait: false })).bartMachineWait(), await (await bart.bartMachineCount(x, y, { wait: false })).bartMachineWait(),
    await (await bart.bartMachineBcf(x, y, y, { wait: false })).bartMachineWait(), await (await bart.bartMachineMulticlass(x, letters, { wait: false })).bartMachineWait()];
  const either: BartMachine | MulticlassModel = await (await bartMachine(x, letters, { multiclassMethod: "logit", wait: false })).bartMachineWait();
  const cv = await bart.bartMachineCV(x, [1, 2, 3], { kCvs: [1, 2], wait: false });
  const share: number | null = cv.bartMachineProgress().crossValidated, chosen: BartMachine = (await cv.bartMachineWait()).model, ofCv: number = cv.bartMachineProgress().numIterations;
  const ofLog: ExtendedModel = (await (await bart.bartMachineCV(x, [1, 2, 3], { responseTransform: "log", wait: false })).bartMachineWait()).model;
  const ofLevels: ExtendedModel = (await (await bart.bartMachineCV(x, letters, { levels: letters, wait: false })).bartMachineWait()).model;
  const ofNoise: BartMachine | ExtendedModel = (await (await bart.bartMachineCV(x, [1, 2, 3], { heteroskedasticCvs: [true, false], wait: false })).bartMachineWait()).model;
  const direct: BartMachine = (await bart.bartMachineCV(x, [1, 2, 3], { wait: true })).model;
  void [rhat, numIterations, first, models, either, share, chosen, ofCv, ofLog, ofLevels, ofNoise, direct];
  void [progress, iterations, timeRemainingEstimate, model, kind, quantile, waited, build instanceof bart.BartMachineBuild, String(build)];
}

async function diagnostics(): Promise<void> {
  const x = { a: [1, 2, 3], group: ["u", "v", null] };
  const model = await bartMachine(x, [1, 2, 3], { keepLeafYAvg: true, useMissingData: true });
  const checked = await model.bartMachineConvergenceDiagnostics(x, { rows: [1, 3], rhatThreshold: 1.05, gewekeFrac1: 0.2, gewekeFrac2: 0.4, gewekeZThreshold: 1, numThreads: 1 });
  const printed: string = checked.text(3) + String(await model.bartMachineConvergenceDiagnostics(null, { numRows: 0 }));
  const rhat = checked.results.rhat;
  const leaves: Int32Array = (await model.leaves(x)).data;
  const same: [number, number, number, number] = (await model.nodePredictionTrainingDataIndices(x, null)).dims;
  const weights: Matrix = await model.getProjectionWeights(x, [{ a: 1, group: "u" }], { numThreads: 2 });
  const values: Float64Array = (await model.extractRawNodeData(0, x)).posterior_mean;
  const residuals: Float64Array = bart.olsResiduals(x, [1, 2, 3]);
  const linear = await bart.linearityTest(x, [1, 2, 3], { numPermutations: 19, stopAlpha: 0.2, seed: 1 });
  const early = await covImportanceTest(x, [1, 2, 3], { covariates: "a", stopAlpha: 0.05 });
  const { matrix, features }: { matrix: Matrix; features: string[] } = bart.dummifyData(x, { useMissingData: true });
  void [printed, rhat, leaves, same, weights, values, residuals, linear.pValue, early.permutedFits, matrix, features, checked instanceof bart.ConvergenceDiagnostics];
}

async function wrappers(): Promise<void> {
  const x = { age: [1, 2, 3], group: ["a", "b", null] };
  const causal = await bart.bartMachineCausal(x, [0, 1, 1], [1, 2, 3], { propensity: [0.4, 0.5, 0.6], overlapRule: "chisq", numTrees: 10, seed: 1 });
  const cate: Float64Array | Matrix = (await causal.predict(x, { newPropensity: [0.5, 0.5, 0.5], confLevel: 0.9 })).cate_mean;
  const ate: number = causal.estimates().estimate[0];
  const survival = await bart.bartMachineSurvival(x, [1, 2, 3], [1, 0, 1], { numTimePoints: 2, onProgress: (share) => share < 1 });
  await survival.bartMachineHazardRatio(x, x, { event: 1 });
  const curves = await survival.predict(x, { rmstHorizon: 2 });
  await bart.bartMachineCompetingRisks(x, [1, 2, 3], [1, 2, 0]);
  const recurrent = await bart.bartMachineRecurrent(x, [[0.5], [], [1, 2]], [1, 2, 3]);
  await recurrent.predict(x, [[0.5], [], [1]], [1, 2, 3]);
  const hurdle = await bart.bartMachineHurdle(x, [0, 1, 2], { logTransform: false });
  await hurdle.predict(x, { seed: 1, keepDraws: true });
  const counts = await bart.bartMachineCount(x, [0, 1, 2], { family: "negative_binomial", exposure: [1, 2, 3], priorSd: 0.5, dispersionPrior: [5, 3] });
  await counts.predict(x, { exposure: 10, keepDraws: true });
  const family: "poisson" | "negative_binomial" = counts.family;
  const again: HurdleModel = bart.HurdleModel.fromBytes(hurdle.toBytes());
  const any = await bartMachineLoad("model.bart");
  if (any instanceof bart.SurvivalModel) void any.times;
  const roles: readonly string[] = again.roles;
  const text: string = causal.summary();
  void [text, cate, ate, curves, roles, survival.numEvents, causal.summaryValues(), causal.fitResults()];
}

async function multiclass(): Promise<void> {
  const model = await bart.bartMachineMulticlass({ a: [1, 2, 3] }, ["x", "y", "z"], { multiclassMethod: "sequential", classOrder: ["z", "y"], numTrees: 10 });
  const p: number = (await model.predict({ a: [1] })).get(0, 2);
  const draws: [number, number, number] = (await model.bartMachineGetPosterior({ a: [1] })).dims;
  const any = await bartMachine({ a: [1, 2, 3] }, ["x", "y", "z"], { multiclassMethod: "probit", referenceClass: "x" });
  const text: string = model.summary();
  const share: number = model.investigateVarImportance({ type: "trees" }).byForest.get(0, 0);
  const pd: [number, number, number] = (await model.pdPlot({ a: [1] }, "a", [1, 2])).averages.dims;
  const drawn: number | undefined = (await model.pdPlot({ a: [1] }, "a", [1, 2], { confLevel: 0.9 })).figure?.description.length;
  const tested: number = (await bart.covImportanceTest({ a: [1, 2, 3] }, ["x", "y", "z"], { multiclassMethod: "sequential", covariates: "a", numPermutations: 9 })).pValue;
  void [text, p, draws, any, model.classes, model.referenceClass, share, pd, drawn, tested];
}

async function studies(): Promise<void> {
  const x = { a: [1, 2, 3] };
  const cv = await kFoldCv(x, [1, 2, 3], { k: [1, 2] }, { lossFunction: "log", probRuleClass: 0.4, kFolds: 3 });
  const best: number | null = cv.best;
  const wrong: number | undefined = cv.confusionMatrices?.[0].get(0, 1);
  const chosen = await bart.bartMachineCV(x, [1, 2, 3], {
    numTreesCvs: [5, 10], kCvs: [2, 3], nuQCvs: [[3, 0.9]], numCutsCvs: [null, 20], sampleKCvs: [false, true], sparseCvs: [true, false], search: "halving", searchBudget: 4, verbose: true, seed: 1,
  });
  const sigsqs: Float64Array = chosen.model.getSigsqs();
  const trials: Float64Array | undefined = chosen.cvTrials?.round;
  const noise = await bart.bartMachineCV(x, [1, 2, 3], { heteroskedasticCvs: [false, true], numVarianceTrees: 5, variancePriorSd: 0.75, lossFunction: "log_density" });
  const varies: boolean = noise.model instanceof bart.ExtendedModel ? noise.model.heteroskedastic : noise.model.numTrees > 0;
  const allVary: boolean = (await bart.bartMachineCV(x, [1, 2, 3], { heteroskedastic: true })).model.heteroskedastic;
  const densities: number | undefined = (await kFoldCv(x, [1, 2, 3], {}, { lossFunction: "log_density", heteroskedastic: true, numVarianceTrees: 5, variancePriorSd: 1 })).pointwiseLogDensity?.get(0, 0);
  const several = await bart.bartMachineCV(x, ["x", "y", "z"], { multiclassMethod: "sequential", kCvs: [1, 2] });
  if (several.model instanceof bart.MulticlassModel) await several.model.bartMachineConvergenceDiagnostics(x, { numRows: 2 });
  const selected = await bart.varSelectionByPermuteCv(x, [1, 2, 3], { kFolds: 3, numTreesFinal: 10, model: { seed: 1 }, verbose: true });
  const names: string[] = selected.selected[selected.bestMethod];
  const model = await bartMachine(x, [1, 2, 3], { verbose: true });
  await model.predict(x, { verbose: true });
  await model.getProjectionWeights(x, null, { regressionKludge: true, yTrain: [1, 2, 3] });
  const share: number = model.getVarPropsOverChain({ type: "trees" }).a + model.splitProbabilities().a + model.splitConcentrations().get(0, 0);
  // @ts-expect-error the number of trees is chosen by the cross-validation
  await bart.bartMachineCV(x, [1, 2, 3], { numTrees: 5 });
  // @ts-expect-error there is no such search
  await bart.bartMachineCV(x, [1, 2, 3], { search: "genetic" });
  void [best, wrong, varies, allVary, densities, sigsqs, trials, names, share, model.getVarCountsOverChain({ type: "trees" })];
}

async function extended(): Promise<void> {
  const x = { a: [1, 2, 3], b: [1, 2, 3], g: ["u", "v", "u"] };
  const model = await bart.bartMachineExtended(x, [1, 2, 3], { linearCovariates: ["a"], randomIntercepts: "g", yUpper: [1, 3, Infinity], heteroskedastic: true, seed: 1 });
  const sd: Float64Array | Matrix = (await model.predict(x, { keepDraws: true, confLevel: 0.9, verbose: true })).sd_mean;
  const noise: Matrix = await model.bartMachineGetSdPosterior(x);
  const chains: string = String(await model.bartMachineConvergenceDiagnostics(x, { rows: [0, 2], numThreads: 1 }));
  void chains;
  const survival = await model.bartMachineAftSurvival(x, [1, 2], { logScale: false, rmstHorizon: 2 });
  const skewed = await bart.bartMachine(x, [1, 2, 3], { nonparametricErrors: true, errorPrior: { nu: 3, maxClusters: 4 }, seed: 1 });
  const density: Results = await skewed.getErrorDensity({ grid: [-1, 0, 1], confLevel: 0.9 });
  void [skewed.nonparametricErrors, density];
  const logged = await bart.bartMachine(x, [1, 2, 3], { responseTransform: "log", seed: 1 });
  const isLog: boolean = logged.logResponse && (await bart.bartMachineCV(x, [1, 2, 3], { responseTransform: "log" })).model.logResponse;
  void isLog;
  // @ts-expect-error there is no such transform
  await bart.kFoldCv(x, [1, 2, 3], {}, { responseTransform: "sqrt" });
  const upper = await bart.bartMachine(x, [1, 2, 3], { quantile: 0.9 });
  const level: number | null = upper.quantile, loss: number = (await upper.bartPredictForTestData(x, [1, 2, 3])).check_loss;
  // @ts-expect-error a probability
  await bart.kFoldCv(x, [1, 2, 3], {}, { quantile: "0.9" });
  const ordinal = await bart.bartMachineOrdinal(x, ["lo", "mid", "hi"], ["lo", "mid", "hi"], { ordinalLink: "cloglog", numTrees: 10 });
  const cut: number = ordinal.getCutpoints().get(0, 0);
  const shares: Record<string, number> = model.trees().getVarPropsOverChain();
  const forest = await bart.bartMachineBcf(x, [0, 1, 1], [1, 2, 3], { numEffectTrees: 10, effectK: 2, impute: false, propensity: [0.4, 0.5, 0.6] });
  const effects = await forest.bcfEffects(x, { propensity: [0.4, 0.5, 0.6] });
  const any = await bartMachineLoad("model.bart");
  if (any instanceof bart.BcfModel) void any.estimates().estimate;
  // @ts-expect-error there is no such link
  await bart.bartMachineOrdinal(x, ["lo"], ["lo"], { ordinalLink: "logit" });
  // @ts-expect-error the linear part is bartMachineExtended's
  await bartMachine(x, [1, 2, 3], { linearCovariates: ["a"] });
  void [sd, noise, survival, cut, shares, effects, await ordinal.predictClass(x)];
}

async function refused(): Promise<void> {
  // @ts-expect-error there is no such option
  await bartMachine([[1]], [1], { trees: 5 });
  // @ts-expect-error a number is wanted
  await bartMachine([[1]], [1], { numTrees: "many" });
  // @ts-expect-error only "mse" and "var"
  await bartMachine([[1]], [1], { sSqY: "ols" });
  // @ts-expect-error thin cannot be in the grid
  await kFoldCv([[1]], [1], { thin: [1] });
  // @ts-expect-error a point has one value of each
  await kFoldCv([[1]], [1], [{ k: [1, 2] }]);
  const model = await bartMachine([[1]], [1]);
  // @ts-expect-error predictions are promises
  const mean: Float64Array = model.predict([[1]]);
  // @ts-expect-error there is no such plot
  bart.plots.plotConvergenceDiagnostics(model, ["trees"]);
  // @ts-expect-error models are made by bartMachine, bartMachineLoad and fromBytes
  new bart.BartMachine();
  // @ts-expect-error overlapRule is "sd" or "chisq"
  await bart.bartMachineCausal([[1]], [1], [1], { overlapRule: "max" });
  // @ts-expect-error there is no such method
  await bart.bartMachineMulticlass([[1]], [1], { multiclassMethod: "softmax" });
  // @ts-expect-error the linearity test has no covariates: it tests them all
  await bart.linearityTest([[1]], [1], { covariates: "x1" });
  // @ts-expect-error the rows to check are numbers
  await model.bartMachineConvergenceDiagnostics([[1]], { rows: ["x1"] });
  // @ts-expect-error the hurdle model has no grid of times
  await bart.bartMachineHurdle([[1]], [1], { numTimePoints: 3 });
  void mean;
}
async function checks() {
  const model = (await bartMachine([[1]], [1])) as BartMachine;
  const check: AssumptionCheck = await model.checkAssumptionHomoskedasticity([[1]], { tests: ["white", "bart"], residuals: "out_of_fold", kFolds: 4, seed: 1 });
  const p: number = check.table[0].p_value;
  await model.checkAssumptionIndependence({ order: [1], groups: ["a"], coordinates: [[1, 2]], tests: "morans_i", onProgress: () => true });
  const residuals: Float64Array = model.checkAssumptionErrorNormality({ plot: false }).residuals;
  const drawn: number | undefined = (await model.checkAssumptionHomoskedasticity([[1]], { heteroPlot: "ys", plot: true })).figure?.png().length;
  const term: string = model.tidy({ type: "trees" })[0].term;
  const rsq: number | undefined = model.glance()["r.squared"];
  const rhat: number | undefined = model.summaryValues().rhat;
  const causal = await bart.bartMachineCausal([[1]], [1], [1]);
  const low: number = causal.tidy({ confLevel: 0.8 })[0]["conf.low"];
  const cate = causal.augment([[1]], [1])[0][".cate"];
  const kernels: string = bart.bartMachineBuildInfo().kernels;
  bart.setBartMachineGpu("nvidia");
  const memory: number | undefined = bart.bartMachineGpuDevices()[0]?.memory;
  void memory;
  // @ts-expect-error there is no such test
  await model.checkAssumptionHomoskedasticity([[1]], { tests: "ljung_box" });
  void [p, residuals, drawn, term, rsq, rhat, low, cate, kernels];
}
async function ordinal() {
  const x = { a: [1, 2, 3], g: ["u", "v", "u"] }, y = ["lo", "mid", "hi"], levels = ["lo", "mid", "hi"];
  const cv = await kFoldCv(x, y, { k: [1, 2], numTrees: [5] }, { levels, lossFunction: "rps", ordinalLink: "probit", linearCovariates: "a", randomIntercepts: "g" });
  const dims: [number, number, number] = cv.predictions.dims;
  const fitted = await bart.bartMachineCV(x, y, { levels, search: "random", searchBudget: 3, lossFunction: "log", seed: 1 });
  const cutpoints: Matrix = fitted.model.getCutpoints();
  const pd = await fitted.model.pdPlot(x, "a", [1, 2], { plot: false });
  const latent: Matrix = pd.latent;
  const pValue: number = (await bart.covImportanceTest(x, y, { levels, covariates: ["a"], stopAlpha: 0.1 })).pValue;
  const share: number = (await bart.investigateVarImportance(x, y, { levels, type: "trees" })).mean.a;
  const pairs: Matrix = (await bart.interactionInvestigator(x, y, { levels })).mean;
  const local: string[] = (await bart.varSelectionByPermute(x, y, { model: { levels, seed: 1 } })).local;
  const best: string = (await bart.varSelectionByPermuteCv(x, y, { model: { levels, ordinalLink: "cloglog" } })).bestMethod;
  void [dims, cutpoints, latent, pd.averages.dims, pValue, share, pairs, local, best];
}

async function modelChecks() {
  const x = [[1], [2]], call = { kFolds: Infinity, seed: 1, numThreads: 1, onProgress: (share: number) => share < 2 };
  const model = await bartMachine(x, [1, 2]) as BartMachine;
  const calibration = await model.checkCalibration(x, { ...call, numBins: 5, foldsVec: [1, 2], plot: false });
  const pit: Float64Array | undefined = calibration.pit, png: Uint8Array | undefined = calibration.figure?.png(), later: Uint8Array = calibration.plot().png();
  const density: number = (await model.logPredictiveDensity(null, { newData: x, newY: [1, null] })).table[0].log_density;
  const predictive = await model.checkPosteriorPredictive(x, { statistics: ["mean", (y) => y.length, { above: (y) => y[0] }], predictions: "out_of_fold" });
  const several = await bart.bartMachineMulticlass(x, ["a", "b"]);
  const errors: Record<string, number> | undefined = (await several.checkCalibration(x, { newData: x, newY: ["a", "b"] })).calibrationError;
  const survival = await (await bart.bartMachineSurvival(x, [1, 2], [0, 1])).checkSurvivalPredictions(x, { newData: x, newTime: [1, 2], newEvent: [true, 0], times: 1 });
  const causal = await (await bart.bartMachineBcf(x, [0, 1], [1, 2])).checkCausalAssumptions(x, { propensity: "model", estimand: "ATT" });
  const regions = await (await bart.bartMachineCount(x, [0, 1])).checkSystematicErrorRegions(x, { newExposure: 2, searchIn: { when: [1, 2] }, minSize: 5 });
  const flagged: boolean | null = (await model.checkExtrapolation(x, [[9]], { plot: true })).table[0].flagged;
  const check: ModelCheck = causal;
  // @ts-expect-error there is no such statistic
  await model.checkPosteriorPredictive(x, { statistics: "median" });
  // @ts-expect-error there is no such estimand
  await model.checkCausalAssumptions(x, { estimand: "LATE" });
  // @ts-expect-error the new data are needed
  await model.checkExtrapolation(x);
  void [pit, png, later, density, predictive.replicated.rows, errors, survival.riskGroups[0].observed, survival.figures?.brier, causal.plot().balance, regions.regionOfRecord, flagged, check.text(5)];
}

void [uses, diagnostics, modelChecks, studies, extended, checks, ordinal, refused];
