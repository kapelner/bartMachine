// Checked by `npm run test:types`: the declarations accept what the guide shows and refuse what is wrong
import bart, { fit, load, fromBytes, crossValidate, permutationTest, selectVariables, defaultOptions, Matrix, BartError, type AssumptionCheck, type BartMachine, type HurdleModel } from "../lib/index.js";

async function uses(): Promise<void> {
  const controller = new AbortController();
  const model: BartMachine = await fit([[1, 2], [3, null]], [1, 2], { numTrees: 10, seed: 1, useMissingData: true, signal: controller.signal, onProgress: (share) => share < 0.5 });
  const classifier = await fit({ age: [1, 2, 3], group: ["a", "b", null] }, ["yes", "no", "yes"], { positiveClass: "yes", sSqY: "var" });
  await fit([{ age: 1, group: "a" }, { age: 2, group: null }], new Float64Array(2));
  const mean: Float64Array = await model.predict(new Matrix(new Float64Array(4), 2, 2), { numThreads: 2 });
  const labels: (string | number | boolean)[] = await classifier.predictClass({ age: [1], group: ["a"] }, { probRule: 0.3 });
  const draws: Matrix = await model.posterior([[1, 2]]);
  const ends: number = (await model.credibleIntervals([[1, 2]], { confLevel: 0.9 })).get(0, 1);
  await model.predictionIntervals([[1, 2]], { numDrawsPerRow: 100 });
  await model.partialDependence([[1, 2]], "x1", [0, 1]);
  const counts: Int32Array = model.splitCounts().column(0);
  const { rhat, essBulk, essTail } = model.convergence();
  const again = fromBytes(model.toBytes(), { classes: ["no", "yes"] });
  await again.save("model.bart");
  (await load("model.bart")).free();
  const cv = await crossValidate([[1], [2]], [1, 2], { k: [1, 2], numTrees: [10] }, { numFolds: 2, folds: [1, 2], seed: 1 });
  const k: number | undefined = cv.points[0].k;
  const paired = await crossValidate([[1], [2]], [1, 2], [{ nu: 3, q: 0.9 }, { nu: 10, q: 0.75 }], { numFolds: 2 });
  const test = await permutationTest([[1], [2]], [1, 2], { columns: ["x1", 0], numPermutations: 9 });
  const chosen: string[] = (await selectVariables([[1], [2]], [1, 2], { numTrees: 5, model: { numBurnIn: 10 } })).globalSe;
  const trees: number | null = defaultOptions().numTrees;
  try {
    await bart.fit([[1]], [1]);
  } catch (e) {
    if (e instanceof BartError && e.code === "INVALID") console.log(e.message);
  }
  const figure = await bart.plots.yVsYhat(model, [[1, 2]], [1], { intervals: "credible" });
  const image: Uint8ClampedArray = figure.pixels({ width: 400, scale: 2 }).data;
  const file: Uint8Array = bart.plots.convergenceDiagnostics(model, ["sigsqs"]).png();
  const importance = await bart.varImportance([[1], [2]], [1, 2], { numReplicates: 3, seed: 1 });
  const share: number = importance.mean.x1;
  (await bart.rmseByNumTrees([[1], [2]], [1, 2], [5, 10], { inSample: true })).figure();
  void [image, file, share, test.figure({ title: "a test" }), model.treeDepths().get(0, 0), model.samplerRecord().sigsqs];
  void [mean, labels, draws, ends, counts, rhat, essBulk, essTail, k, test.pValue, chosen, trees, model.columns[0].levels, model.features, model.classes];
}

async function diagnostics(): Promise<void> {
  const x = { a: [1, 2, 3], group: ["u", "v", null] };
  const model = await fit(x, [1, 2, 3], { keepLeafYAvg: true, useMissingData: true });
  const checked = await model.convergenceDiagnostics(x, { rows: [1, 3], rhatThreshold: 1.05, gewekeFrac1: 0.2, gewekeFrac2: 0.4, gewekeZThreshold: 1, numThreads: 1 });
  const printed: string = checked.text(3) + String(await model.convergenceDiagnostics(null, { numRows: 0 }));
  const rhat = checked.results.rhat;
  const leaves: Int32Array = (await model.leaves(x)).data;
  const same: [number, number, number, number] = (await model.sameLeaf(x, null)).dims;
  const weights: Matrix = await model.projectionWeights(x, [{ a: 1, group: "u" }], { numThreads: 2 });
  const values: Float64Array = (await model.nodeTable(0, x)).posterior_mean;
  const residuals: Float64Array = bart.olsResiduals(x, [1, 2, 3]);
  const linear = await bart.linearityTest(x, [1, 2, 3], { numPermutations: 19, stopAlpha: 0.2, seed: 1 });
  const early = await permutationTest(x, [1, 2, 3], { columns: "a", stopAlpha: 0.05 });
  const { matrix, features }: { matrix: Matrix; features: string[] } = bart.modelMatrix(x, { useMissingData: true });
  void [printed, rhat, leaves, same, weights, values, residuals, linear.pValue, early.permutedFits, matrix, features, checked instanceof bart.ConvergenceDiagnostics];
}

async function wrappers(): Promise<void> {
  const x = { age: [1, 2, 3], group: ["a", "b", null] };
  const causal = await bart.fitCausal(x, [0, 1, 1], [1, 2, 3], { propensity: [0.4, 0.5, 0.6], overlapRule: "chisq", numTrees: 10, seed: 1 });
  const cate: Float64Array | Matrix = (await causal.predict(x, { propensity: [0.5, 0.5, 0.5], confLevel: 0.9 })).cate_mean;
  const ate: number = causal.estimates().estimate[0];
  const survival = await bart.fitSurvival(x, [1, 2, 3], [1, 0, 1], { numTimePoints: 2, onProgress: (share) => share < 1 });
  await survival.hazardRatio(x, x, { event: 1 });
  const curves = await survival.predict(x, { horizon: 2 });
  await bart.fitCompetingRisks(x, [1, 2, 3], [1, 2, 0]);
  const recurrent = await bart.fitRecurrent(x, [[0.5], [], [1, 2]], [1, 2, 3]);
  await recurrent.predict(x, [[0.5], [], [1]], [1, 2, 3]);
  const hurdle = await bart.fitHurdle(x, [0, 1, 2], { logTransform: false });
  await hurdle.predict(x, { seed: 1, keepDraws: true });
  const again: HurdleModel = bart.HurdleModel.fromBytes(hurdle.toBytes());
  const any = await load("model.bart");
  if (any instanceof bart.SurvivalModel) void any.times;
  const roles: readonly string[] = again.roles;
  const text: string = causal.summaryText();
  void [text, cate, ate, curves, roles, survival.numEvents, causal.summary(), causal.fitResults()];
}

async function multiclass(): Promise<void> {
  const model = await bart.fitMulticlass({ a: [1, 2, 3] }, ["x", "y", "z"], { method: "sequential", classOrder: ["z", "y"], numTrees: 10 });
  const p: number = (await model.predict({ a: [1] })).get(0, 2);
  const draws: [number, number, number] = (await model.posterior({ a: [1] })).dims;
  const any = await fit({ a: [1, 2, 3] }, ["x", "y", "z"], { method: "probit", referenceClass: "x" });
  const text: string = model.summary();
  const share: number = model.varImportance({ countTrees: true }).byForest.get(0, 0);
  const pd: [number, number, number] = (await model.partialDependence({ a: [1] }, "a", [1, 2])).dims;
  const drawn: number = (await bart.plots.partialDependence(model, { a: [1] }, "a", [1, 2], { confLevel: 0.9 })).description.length;
  const tested: number = (await bart.permutationTest({ a: [1, 2, 3] }, ["x", "y", "z"], { method: "sequential", columns: "a", numPermutations: 9 })).pValue;
  void [text, p, draws, any, model.classes, model.referenceClass, share, pd, drawn, tested];
}

async function studies(): Promise<void> {
  const x = { a: [1, 2, 3] };
  const cv = await crossValidate(x, [1, 2, 3], { k: [1, 2] }, { loss: "log", probRule: 0.4, numFolds: 3 });
  const best: number | null = cv.best;
  const wrong: number | undefined = cv.confusionMatrices?.[0].get(0, 1);
  const chosen = await bart.fitCv(x, [1, 2, 3], {
    numTreesCvs: [5, 10], kCvs: [2, 3], nuQCvs: [[3, 0.9]], numCutsCvs: [null, 20], search: "halving", searchBudget: 4, verbose: true, seed: 1,
  });
  const sigsqs: Float64Array = chosen.model.sigsqs();
  const trials: Float64Array | undefined = chosen.cvTrials?.round;
  const several = await bart.fitCv(x, ["x", "y", "z"], { method: "sequential", kCvs: [1, 2] });
  if (several.model instanceof bart.MulticlassModel) await several.model.convergenceDiagnostics(x, { numRows: 2 });
  const selected = await bart.selectVariablesCv(x, [1, 2, 3], { numFolds: 3, numTreesFinal: 10, model: { seed: 1 }, verbose: true });
  const names: string[] = selected.selected[selected.bestMethod];
  const model = await fit(x, [1, 2, 3], { verbose: true });
  await model.predict(x, { verbose: true });
  await model.projectionWeights(x, null, { regressionKludge: true, yTrain: [1, 2, 3] });
  const share: number = model.inclusionProportions({ countTrees: true }).a + model.splitProbabilities().a + model.splitConcentrations().get(0, 0);
  // @ts-expect-error the number of trees is chosen by the cross-validation
  await bart.fitCv(x, [1, 2, 3], { numTrees: 5 });
  // @ts-expect-error there is no such search
  await bart.fitCv(x, [1, 2, 3], { search: "genetic" });
  void [best, wrong, sigsqs, trials, names, share, model.splitCounts({ countTrees: true })];
}

async function extended(): Promise<void> {
  const x = { a: [1, 2, 3], b: [1, 2, 3], g: ["u", "v", "u"] };
  const model = await bart.fitExtended(x, [1, 2, 3], { linearCovariates: ["a"], randomIntercepts: "g", yUpper: [1, 3, Infinity], heteroskedastic: true, seed: 1 });
  const sd: Float64Array | Matrix = (await model.predict(x, { keepDraws: true, confLevel: 0.9, verbose: true })).sd_mean;
  const survival = await model.aftSurvival(x, [1, 2], { logScale: false, horizon: 2 });
  const ordinal = await bart.fitOrdinal(x, ["lo", "mid", "hi"], ["lo", "mid", "hi"], { link: "cloglog", numTrees: 10 });
  const cut: number = ordinal.cutpoints().get(0, 0);
  const shares: Record<string, number> = model.trees().inclusionProportions();
  const forest = await bart.fitBcf(x, [0, 1, 1], [1, 2, 3], { numEffectTrees: 10, effectK: 2, propensity: [0.4, 0.5, 0.6] });
  const effects = await forest.predict(x, { propensity: [0.4, 0.5, 0.6] });
  const any = await load("model.bart");
  if (any instanceof bart.BcfModel) void any.estimates().estimate;
  // @ts-expect-error there is no such link
  await bart.fitOrdinal(x, ["lo"], ["lo"], { link: "logit" });
  // @ts-expect-error the linear part is fitExtended's
  await fit(x, [1, 2, 3], { linearCovariates: ["a"] });
  void [sd, survival, cut, shares, effects, await ordinal.predictClass(x)];
}

async function refused(): Promise<void> {
  // @ts-expect-error there is no such option
  await fit([[1]], [1], { trees: 5 });
  // @ts-expect-error a number is wanted
  await fit([[1]], [1], { numTrees: "many" });
  // @ts-expect-error only "mse" and "var"
  await fit([[1]], [1], { sSqY: "ols" });
  // @ts-expect-error thin cannot be in the grid
  await crossValidate([[1]], [1], { thin: [1] });
  // @ts-expect-error a point has one value of each
  await crossValidate([[1]], [1], [{ k: [1, 2] }]);
  const model = await fit([[1]], [1]);
  // @ts-expect-error predictions are promises
  const mean: Float64Array = model.predict([[1]]);
  // @ts-expect-error there is no such plot
  bart.plots.convergenceDiagnostics(model, ["trees"]);
  // @ts-expect-error models are made by fit, load and fromBytes
  new bart.BartMachine();
  // @ts-expect-error overlapRule is "sd" or "chisq"
  await bart.fitCausal([[1]], [1], [1], { overlapRule: "max" });
  // @ts-expect-error there is no such method
  await bart.fitMulticlass([[1]], [1], { method: "softmax" });
  // @ts-expect-error the linearity test has no columns: it tests them all
  await bart.linearityTest([[1]], [1], { columns: "x1" });
  // @ts-expect-error the rows to check are numbers
  await model.convergenceDiagnostics([[1]], { rows: ["x1"] });
  // @ts-expect-error the hurdle model has no grid of times
  await bart.fitHurdle([[1]], [1], { numTimePoints: 3 });
  void mean;
}
async function checks() {
  const model = (await fit([[1]], [1])) as BartMachine;
  const check: AssumptionCheck = await model.checkAssumptionHomoskedasticity([[1]], { tests: ["white", "bart"], residuals: "out_of_fold", kFolds: 4, seed: 1 });
  const p: number = check.table[0].p_value;
  await model.checkAssumptionIndependence({ order: [1], groups: ["a"], coordinates: [[1, 2]], tests: "morans_i", onProgress: () => true });
  const residuals: Float64Array = model.checkAssumptionErrorNormality({ plot: false }).residuals;
  const drawn: number | undefined = (await model.checkAssumptionHomoskedasticity([[1]], { heteroPlot: "ys", plot: true })).figure?.png().length;
  const term: string = model.tidy({ type: "trees" })[0].term;
  const rsq: number | undefined = model.glance()["r.squared"];
  const rhat: number | undefined = model.summaryValues().rhat;
  const causal = await bart.fitCausal([[1]], [1], [1]);
  const low: number = causal.tidy({ confLevel: 0.8 })[0]["conf.low"];
  const cate = causal.augment([[1]], [1])[0][".cate"];
  const kernels: string = bart.buildInfo().kernels;
  // @ts-expect-error there is no such test
  await model.checkAssumptionHomoskedasticity([[1]], { tests: "ljung_box" });
  void [p, residuals, drawn, term, rsq, rhat, low, cate, kernels];
}
void [uses, diagnostics, studies, extended, checks, refused];
