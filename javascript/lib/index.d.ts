/**
 * Bayesian additive regression trees (BART) for regression and classification, on the C++ engine of the R package bartMachine.
 *
 * In Node the engine is a compiled addon and long calls run on a thread of Node's pool. In a browser it is WebAssembly with one thread: a call blocks the
 * thread it is made on (use a Web Worker), `numThreads` has no effect, and `signal` is only looked at when the engine reports its progress.
 *
 * @packageDocumentation
 */

/** A column of data: numbers or booleans (a numeric column), or strings (a factor, whose levels are sorted by their bytes). null, undefined and NaN are missing. */
export type Column = ArrayLike<number | boolean | null | undefined> | ArrayLike<string | null | undefined>;

/**
 * Data: rows of numbers (the columns are then called x1, x2, ...), a {@link Matrix}, an object or Map of columns by name, or an array of records such as
 * `[{ age: 31, group: "a" }, ...]`. Missing values need `useMissingData: true`.
 */
export type Data =
  | ArrayLike<number | null | undefined>[]
  | Matrix
  | Record<string, Column>
  | Map<string, Column>
  | Record<string, number | boolean | string | null | undefined>[];

/** The label of a class */
export type Label = string | number | boolean;

/** Numbers in rows and columns, kept column by column in `data`. */
export class Matrix<T extends Float64Array | Int32Array = Float64Array> {
  constructor(data: T, rows: number, columns: number);
  readonly data: T;
  readonly rows: number;
  readonly columns: number;
  get(row: number, column: number): number;
  /** A copy of a row */
  row(i: number): number[];
  /** A view of a column */
  column(j: number): T;
  /** An array per row */
  toArrays(): number[][];
}

/** An error of the engine: `INVALID` for a wrong argument, `INTERRUPTED` when `onProgress` returned false, `FAILED` for anything else. */
export class BartError extends Error {
  readonly code: "INVALID" | "INTERRUPTED" | "FAILED";
}

/** The options of a model. One that is left out, null or undefined has the engine's default: see {@link defaultOptions}. */
export interface ModelOptions {
  /** Trees in the sum */
  numTrees?: number | null;
  /** First iterations of every chain, which are dropped */
  numBurnIn?: number | null;
  /** Posterior draws that are kept, in all chains together. 0 (the default): 1500 for binary classification with a sampled k, else 1000 */
  numSamples?: number | null;
  /** Base of the prior probability that a node is split */
  alpha?: number | null;
  /** How fast that probability falls with the depth of the node */
  beta?: number | null;
  /** Shrinkage of the leaf values: larger is smoother */
  k?: number | null;
  /** Quantile of the prior of sigma^2 at which the estimate from the data is put (regression) */
  q?: number | null;
  /** Degrees of freedom of the prior of sigma^2 (regression) */
  nu?: number | null;
  /** How often the sampler tries to grow, prune and change a tree: three weights */
  mhProbSteps?: ArrayLike<number> | null;
  /** Independent chains; 0: one per thread. Set it, with `seed`, for the same model on every machine. */
  numChains?: number | null;
  /** Keep every thin-th draw of a chain */
  thin?: number | null;
  /** Split values from a grid of so many in the range of a column; 0: those of the data */
  numCuts?: number | null;
  /** Start the chains from trees drawn from the prior */
  dispersedStarts?: boolean | null;
  /** The change step may alter any split and not only the lowest ones */
  changeAnyNode?: boolean | null;
  /**
   * Draw the shrinkage along with the trees, `k` being the start: 1 (or true) always, 0 (or false) never, -1 (the default since engine 2.3.0) for a
   * classification only
   */
  sampleK?: number | boolean | null;
  /**
   * Learn which predictors to split on (Linero's sparse Dirichlet prior), for many predictors of which few matter: true (or 1), false (or 0), or -1 (the
   * default): on, but off for {@link bartMachineCausal}, whose small average effects it shrinks
   */
  sparse?: number | boolean | null;
  /** So many burn-in iterations build every tree anew from its root, to start from good trees */
  numWarmStart?: number | null;
  /** Split a factor of many levels by so many random orders of its levels; 0: an indicator per level */
  factorOrders?: number | null;
  /** Let the trees send missing values left or right; without it they are an error */
  useMissingData?: boolean | null;
  /** With `useMissingData`, also add a feature that says where each feature is missing */
  missingIndicators?: boolean | null;
  /**
   * The estimate for the prior of sigma^2: "mse" of a linear regression ("var" if that leaves fewer than a fifth of the rows as degrees of freedom),
   * "mse_df", its squared residuals divided by the degrees of freedom, or "var", the variance of y
   */
  sSqY?: "mse" | "mse_df" | "var" | null;
  /**
   * "log": a regression of log(y), y above 0, whose predictions, intervals and errors of {@link kFoldCv} are on the scale of y. For {@link bartMachine},
   * {@link bartMachineExtended}, {@link bartMachineCV} and {@link kFoldCv}; an error elsewhere. "none" (the default): a model of y
   */
  responseTransform?: "none" | "log" | null;
  /**
   * A probability strictly between 0 and 1: a regression of that quantile of y instead of its mean, e.g. 0.5 for the median (quantile BART). For {@link bartMachine},
   * {@link bartMachineExtended} and {@link kFoldCv}, whose errors are then the check loss. Not to be confused with `q`
   */
  quantile?: number | null;
  /**
   * The errors of a regression are not assumed normal: their distribution, the same at every x, is a Dirichlet-process mixture of normals, estimated with the trees. For
   * {@link bartMachine} and {@link bartMachineExtended}, with `linearCovariates` or without; an error elsewhere. See {@link ExtendedModel.getErrorDensity}
   */
  nonparametricErrors?: boolean | null;
  /** With `nonparametricErrors`, any of the parts of its prior */
  errorPrior?: ErrorPrior | null;
  /** That estimate itself, on the scale of y */
  sigSqEst?: number | null;
  /** Of the random numbers; without it every fit differs */
  seed?: number | null;
  /** A weight per column of the data: how often it is proposed for a split */
  covPriorVec?: ArrayLike<number> | null;
  /** Groups of columns (names or numbers from 0) that may interact */
  interactionConstraints?: (string | number)[][] | null;
  /**
   * The kept trees also hold the average response in every leaf, for the posterior means of {@link BartMachine.extractRawNodeData}. It changes no draw and
   * not the model's bytes: the averages are kept in memory only.
   */
  keepLeafYAvg?: boolean | null;
}

/** R's `error_prior`. The model's own `nu` and `q` are not used with nonparametric errors */
export interface ErrorPrior {
  /** Degrees of freedom of the prior of the variance of a cluster (10); above 2 */
  nu?: number;
  /** The probability that this variance is below the estimate of sigma^2 from the data (0.95) */
  q?: number;
  /** The scale of the clusters' means is the largest residual of the linear regression divided by this (10) */
  meanScale?: number;
  /** The prior of the concentration goes up to the value that makes about so many clusters likely: a tenth of the number of rows, rounded down, at least 2 */
  maxClusters?: number;
  /** The power of that prior (0.5) */
  power?: number;
  /** A fixed concentration; it is sampled unless it is given */
  concentration?: number;
}

export interface CallOptions {
  /** By default the number of processors in Node; in a browser there is one thread. */
  numThreads?: number;
  /** Stops the call, which then rejects with the signal's reason. */
  signal?: AbortSignal;
}

/** Of the predictions at new data */
export interface PredictOptions extends CallOptions {
  /**
   * Warn (`console.warn`), as R does, of columns, and levels of factors, that the training data did not have. Predictions ignore them in any case. The
   * default is false.
   */
  verbose?: boolean;
}

/** What the prediction at a row is of its posterior draws (R's `summarize_posterior_via`): their mean, their median, or the peak of a kernel density of them */
export type SummarizePosteriorVia = "mean" | "median" | "mode";

/** Of everything that fits models */
export interface VerboseOptions {
  /**
   * Print (`console.log`) what R prints with `verbose = TRUE` before it builds a model (the settings, and warnings about the data), and of a
   * cross-validation the settings it tries and chooses; a variable selection warns (`console.warn`) if there are too few permutations for any variable to be
   * selected. The default is false. The other functions, and the fits of causal, survival, recurrent and hurdle models, take it but print nothing, as R.
   */
  verbose?: boolean;
}

/** Of {@link bartMachine}, {@link bartMachineExtended}, {@link bartMachineOrdinal} and {@link bartMachineCV} (of the model that it builds) */
export interface IllustrationOptions {
  /**
   * Also draw the trees, to PNG files in the working directory, a file per posterior sample with its trees side by side: `BART_sample_00001.png`,
   * `BART_sample_00002.png`, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and there are as many files as
   * samples: use it with few trees and samples. Not for three or more classes, as in R, and not in a browser, which has no files. The default is false.
   */
  printTreeIllustrations?: boolean;
}

/** The convergence of the draws after the burn-in so far, the same number from every chain: the list `convergence` of R's `bart_machine_progress()` */
export interface BuildConvergence {
  /**
   * Of `"f(x)"`, the largest split R-hat and the smallest effective sizes of `numRows` training rows, and, if the model has a single one, of `"sigma^2"`: a column for each number,
   * NaN where there is none
   */
  diagnostics: { quantity: string[]; rhat: Float64Array; essBulk: Float64Array; essTail: Float64Array };
  numRows: number;
  numChains: number;
  numDrawsPerChain: number;
  /** If more than 1, only 1 of every so many of these draws was used */
  every: number;
  /** Why there are no numbers; null if there are */
  reason: string | null;
}

/** How far a {@link BartMachineBuild} is: what R's `bart_machine_progress()` returns */
export interface BuildProgress {
  /** How many iterations each chain has done, burn-in included */
  iterations: number[];
  /** How many each will do */
  numIterations: number;
  /** The draws after the burn-in so far, of all chains */
  numSamplesCompleted: number;
  /** The draws that were asked for */
  numSamples: number;
  /** The share of the iterations that is done; of several models or a cross-validation about the share of all the work */
  progress: number;
  /** Whether nothing runs any more */
  done: boolean;
  /** Whether `bartMachineStop` ended the build */
  stopped: boolean;
  /** Whether it ended by an error, with which `bartMachineWait` rejects */
  failed: boolean;
  timeElapsedInMin: number;
  /** In minutes; null before the first iteration, after a stop and when done */
  timeRemainingEstimate: number | null;
  /** The names of the models, if there are several: see {@link SeveralModelsProgress} */
  models: null;
  /** Of a cross-validation, about the share of it that is done; `iterations` and `numSamplesCompleted` are those of the model after it. Else null */
  crossValidated: number | null;
  /** null for the kinds of model that do not show their draws, and if it was not asked for */
  convergence: BuildConvergence | null;
  /**
   * Of the mean prediction, as a share of the variance of y. It falls as chains or draws are added and is no sign of convergence. null if it is not known
   */
  samplingError: number | null;
}

/** What `bartMachineWatch` gives of a build: the progress at the time of the plot, the plot, and the draws in it */
export interface WatchedProgress extends BuildProgress {
  /**
   * sigma^2, or the number of leaves of a model without a single one, of every chain by iteration, with a gray line at the end of the burn-in and the convergence so far as subtitle.
   * null if no chain has begun
   */
  figure: Figure | null;
  /** Columns with an element for every iteration of every chain so far, burn-in included */
  draws: {
    /** From 1 */
    chain: Float64Array;
    /** From 0, the start of the chain */
    iteration: Float64Array;
    /** Only if the model has a single sigma^2 */
    sigsq?: Float64Array;
    /** Of all trees */
    numLeaves: Float64Array;
  };
}

/**
 * The {@link BuildProgress} of several models that belong together: `propensity` and `outcome` of causal effects, `event_1`, `event_2`, ... of competing risks, `zero` and
 * `positive` of a hurdle model, the binary models of the multiclass method "sequential". `numSamplesCompleted` counts the draws that all of them have, of causal effects those of the
 * outcome model.
 */
export interface SeveralModelsProgress extends Omit<BuildProgress, "iterations" | "numIterations" | "models"> {
  /** A row for each chain and a column for each model */
  iterations: Matrix;
  /** Of each model */
  numIterations: number[];
  models: string[];
}

/** What `bartMachineProgress` of a build of this model gives: where there can be several models, `models` tells which of the two it is */
export type ProgressOf<Model> = [Model] extends [BartMachine | ExtendedModel | CvFit<BartMachine | ExtendedModel>] ? BuildProgress : BuildProgress | SeveralModelsProgress;

/**
 * A model that the engine is building in the background, on threads of its own, made by `wait: false` of {@link bartMachine} and the other functions that build a model
 * (R's `wait = FALSE`), in Node only. It is no model yet: `bartMachineWait` gives that. `String(build)` is what R prints of it. The build ends with the
 * program, some time after nothing refers to it any more, or with `free()`.
 */
export class BartMachineBuild<Model = BartMachine | ExtendedModel> {
  private constructor();
  /**
   * R's `bart_machine_progress()`: how far the model is, and how well its chains agree so far. verbose: also print it (`console.log`), as R does. convergence (true): whether to
   * calculate the convergence and the sampling error, which can take a second or two when there are many draws, and JavaScript waits for it: give false to ask often. Only the models of
   * {@link bartMachine} for up to two classes, {@link bartMachineExtended} and {@link bartMachineOrdinal} have them. They only inform: a small R-hat does not prove convergence, and
   * stopping when it looks good makes it too optimistic.
   */
  bartMachineProgress(options?: { verbose?: boolean; convergence?: boolean }): ProgressOf<Model>;
  /**
   * R's `bart_machine_watch()`: plots the draws so far until the build has ended. onPlot gets every plot, with the progress: it may send `now.figure.png()` to a page or write it to
   * a file, is awaited, and ends the watching when it gives (or resolves to) false. It is not called before the first iteration. timeDelayInSeconds (5): the time between two plots, at
   * least 0.1; null plots once. verbose: also print the progress every time, as R does. signal ends the watching, not the build, and rejects. Resolves to the last progress, with its figure.
   * JavaScript is free meanwhile, and watching does not change the model. Rejects for the kinds of model that do not show their draws while they are built, those whose progress has no `convergence`.
   */
  bartMachineWatch(options?: {
    timeDelayInSeconds?: number | null;
    onPlot?: ((now: WatchedProgress) => unknown) | null;
    verbose?: boolean;
    signal?: AbortSignal;
  }): Promise<WatchedProgress>;
  /**
   * R's `bart_machine_stop()`: ends the build early, and returns at once. `bartMachineWait` then gives the model with the draws that were made after the burn-in, the same number
   * from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its seed,
   * chains and samples gives. A build that has ended stays as it is.
   *
   * The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the model of a
   * cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
   */
  bartMachineStop(options?: { verbose?: boolean }): this;
  /**
   * R's `bart_machine_wait()`: resolves, when the model is built, to what the function that started it gives with `wait: true` (a {@link CvFit} of {@link bartMachineCV}), the same one
   * every time. With a seed it is the model that `wait: true` gives. signal ends the waiting, not the build. Rejects with a {@link BartError} of code `FAILED` if the build failed, or was
   * stopped before there was a model: before the burn-in was over, while propensity scores were estimated or during a cross-validation.
   */
  bartMachineWait(options?: { signal?: AbortSignal }): Promise<Model>;
  /** Gives the build up, if it still runs, and frees it. A model that it gave stays. */
  free(): void;
  toString(): string;
}

/** Of {@link bartMachine} and the other functions that build a model */
export interface WaitOptions {
  /**
   * false resolves to a {@link BartMachineBuild} as soon as the data are prepared, while the model is built in the background: ask it, stop it or wait for it. In Node only, as
   * WebAssembly has no threads here, and without `onProgress` and `signal`. The default is true.
   */
  wait?: boolean;
}

export interface WorkOptions extends CallOptions, VerboseOptions {
  /** Whether numbers in y are classes. By default the type of y decides: strings and booleans are classes. */
  classification?: boolean;
  /** The class whose probability is predicted. By default the second of the two in sorted order. */
  positiveClass?: Label;
  /**
   * Called now and then with the share of the work that is done. If it returns false, the call rejects with a {@link BartError} of code `INTERRUPTED`; what it
   * throws rejects the call. In Node it is called on JavaScript's thread while the work goes on, so shares may be left out.
   */
  onProgress?: (share: number) => boolean | void;
}

export type FitOptions = ModelOptions & WorkOptions;

/** Of the draws of sigma^2 or, for classification, of the number of leaves. NaN where they cannot be computed. */
export interface Convergence {
  /** Split R-hat, which is close to 1 (below 1.01, or at least 1.05) if the chains agree */
  rhat: number;
  /** The number of independent draws they are worth, for means */
  essBulk: number;
  /** The same for the ends of intervals */
  essTail: number;
}

/**
 * R's `bart_machine_convergence_diagnostics()` of a model ({@link BartMachine.bartMachineConvergenceDiagnostics}): rank-normalised split R-hat, bulk and tail ESS
 * and Geweke z-scores of sigma^2 (regression), k (if sampled), the number of leaves and f(x) at rows of the training data, with the flags.
 * `String(diagnostics)` (and `console.log` in Node) is R's `print()`.
 */
export class ConvergenceDiagnostics {
  private constructor();
  /**
   * By R's names, a {@link Matrix} for a matrix: per quantity (sigma^2, k, number of leaves, then the rows) `quantity` (0 sigma^2, 1 k, 2 number of
   * leaves, 3 f(x), 5 tau^2 of random intercepts), `row` (the row number from 0; NaN but for f(x)), `rhat`, `ess_bulk`, `ess_tail`, `flag`, `geweke_z_max`, `geweke_flag`,
   * `geweke_z` (quantities x chains); and `max_rhat`, `converged`, `num_chains`, `draws_per_chain`, `thin`, `draws_per_chain_f`, `chains_f` (the
   * chains used for f(x), from 0), `rows` (from 0), `rhat_threshold`, `geweke_frac`, `geweke_z_threshold`, `dispersed_starts`, `classification`.
   * NaN is R's NA. The printed text numbers the rows from 1, as R's does.
   *
   * Of a {@link MulticlassModel}, the quantities are the number of leaves of every forest (2) and the probability of every class at the rows (4; all
   * rows of the first class first), and there is one more result: `class`, the number (from 0, in `classes`) of the class of each quantity.
   */
  readonly results: Readonly<Results>;
  /** R's `print()` of the diagnostics, line for line (its row numbers are from 1, as R's); maxRowsShown (10): the rows of f(x) named among those flagged */
  text(maxRowsShown?: number): string;
  /** The text with R's defaults */
  toString(): string;
}

/** What is counted: the splits on a feature (the default), or the trees that use it */
export type CountType = "splits" | "trees";

/** Of {@link BartMachine.bartMachineConvergenceDiagnostics}, with R's defaults */
export interface ConvergenceOptions extends CallOptions {
  /** So many evenly spaced rows of the training data are checked: 50 with the data, 0 without */
  numRows?: number;
  /** The rows to check instead, numbered from 0 (as in the results; the printed text numbers them from 1, as R's) */
  rows?: ArrayLike<number>;
  /** 1.01 */
  rhatThreshold?: number;
  /** The first share of a chain for the Geweke test (0.1) */
  gewekeFrac1?: number;
  /** The last share (0.5) */
  gewekeFrac2?: number;
  /** 1.96 */
  gewekeZThreshold?: number;
}

/** The nodes of the trees of one posterior sample ({@link BartMachine.extractRawNodeData}): a row per node, the trees in order and the nodes of a tree root first. NaN where not defined. */
export interface NodeTable {
  /** 0, ..., numTrees - 1 */
  tree: Float64Array;
  /** The position in the tree, from 0: 0 for the root (that of {@link BartMachine.leaves}) */
  node: Float64Array;
  /** Not an index: 0 at the root */
  depth: Float64Array;
  /** 1 or 0 */
  is_leaf: Float64Array;
  /** The position (node) of the left daughter, NaN for a leaf; the right one is the next */
  left: Float64Array;
  /** The feature split on, a number from 0 in `features`; NaN for a leaf */
  split_feature: Float64Array;
  /** Records with a value at most this go left */
  split_value: Float64Array;
  /** 1 if records missing the feature go right */
  missing_right: Float64Array;
  /** On the scale of the trees (the response scaled to -1/2, ..., 1/2, or the probit) */
  leaf_value: Float64Array;
  /** Training records in the node: needs the training data */
  num_records: Float64Array;
  /** Of a leaf: the average of what its tree was fitted to, with `keepLeafYAvg` */
  y_avg: Float64Array;
  /** Of a leaf value: need the training data and, for the mean, `keepLeafYAvg` */
  posterior_mean: Float64Array;
  posterior_variance: Float64Array;
}

/**
 * A fitted model (the class; {@link bartMachine}, with a small b, is the function that fits it), made by {@link bartMachine}, {@link bartMachineLoad} or {@link fromBytes}. It does not change. New data (`x` in the methods) have the columns of the training
 * data by name, in any order, or, as rows of numbers, in the same order.
 */
export class BartMachine {
  private constructor();
  readonly classification: boolean;
  /** The labels of the two classes; `predict` gives the probability of the second. Of a loaded model they are the
   * strings that its file holds, unless it was loaded with `classes`. null for a regression, and for a model from a file without labels. */
  readonly classes: readonly [Label, Label] | null;
  readonly numTrees: number;
  /** The number of posterior draws */
  readonly numSamples: number;
  /** The columns of the training data: the levels of a factor, null for numbers */
  readonly columns: readonly { readonly name: string; readonly levels: readonly string[] | null }[];
  /** What the trees split on: the numeric columns, an indicator `<column>_<level>` per level of each factor and, with `missingIndicators`, `M_<feature>` */
  readonly features: readonly string[];
  /** R's `get_sigsqs()`: the draws of sigma^2, the variance of the errors (regression; empty for classification) */
  getSigsqs(): Float64Array;
  /** R's `get_var_counts_over_chain()`: the number of splits on each feature in each draw, draws x features. type "trees": the number of trees that split on it */
  getVarCountsOverChain(options?: { type?: CountType }): Matrix<Int32Array>;
  /**
   * R's `get_var_props_over_chain()`: the share of all splits that are on each feature, a measure of its importance. type "trees": the share in the
   * counts of the trees that use the features.
   */
  getVarPropsOverChain(options?: { type?: CountType }): Record<string, number>;
  /**
   * The posterior means of the probabilities with which the sparse prior proposes each feature for a split (R's `fit$split_probs`). An error for a model
   * without that prior (`sparse: false`), and for one that was loaded, which does not keep them.
   */
  splitProbabilities(): Record<string, number>;
  /**
   * The draws of the concentration of the Dirichlet distribution of {@link splitProbabilities} after every iteration of every chain, the burn-in included:
   * (iterations + 1) x chains, the first row being the start (R's `fit$split_concentrations`). Errors as there.
   */
  splitConcentrations(): Matrix;
  /** How many trees split on one feature below a split on the other: features x features, upper triangle */
  interactionCounts(): Matrix<Int32Array>;
  convergence(): Convergence;
  /**
   * R's `bart_machine_convergence_diagnostics()`, with R's defaults. x: the training data, needed to check f(x) at its rows (a model does not keep
   * them); without it (null) f(x) is not checked. `String()` of the result is R's `print()`.
   * R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to 1.8
   * in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones. Worry
   * if the predictions, or their error out of sample, change from seed to seed; then use more chains or draws.
   */
  bartMachineConvergenceDiagnostics(x?: Data | null, options?: ConvergenceOptions): Promise<ConvergenceDiagnostics>;
  /** The leaf that every row of x reaches in every tree, by its position in the tree (the `node` of {@link extractRawNodeData}, from 0 at the root): rows x numSamples x numTrees */
  leaves(x: Data, options?: CallOptions): Promise<ArrayOf<Int32Array, 3>>;
  /**
   * R's `node_prediction_training_data_indices()`: 1 where a row of xNew (null: the training data) and a training row reach the same leaf of a tree,
   * new rows x numSamples x numTrees x training rows. xTrain must be the data the model was fitted to, which a model does not keep.
   */
  nodePredictionTrainingDataIndices(xTrain: Data, xNew?: Data | null, options?: CallOptions): Promise<ArrayOf<Uint8Array, 4>>;
  /**
   * R's `get_projection_weights()`: the weight of every training row in the prediction at every row of xNew (null: the training data), new rows x
   * training rows. xTrain must be the data the model was fitted to. regressionKludge: as R's `regression_kludge`, times the slope of the least-squares
   * line of the predictions at xNew on the averages of yTrain (the response the model was fitted to, needed for it) with these weights; regression only.
   */
  getProjectionWeights(
    xTrain: Data,
    xNew?: Data | null,
    options?: CallOptions & { regressionKludge?: boolean; yTrain?: ArrayLike<number> },
  ): Promise<Matrix>;
  /**
   * R's `extract_raw_node_data()` of posterior sample `g` (from 0; R's is from 1). With xTrain, the data the model was fitted to, also
   * the numbers of records and the posterior moments of the leaves (the mean needs `keepLeafYAvg`).
   */
  extractRawNodeData(g?: number, xTrain?: Data | null, options?: CallOptions): Promise<NodeTable>;
  /**
   * R's `summary()` (and `print()`) of the model, line for line: the settings, the size of the training data, the time it took, sigma^2 before and
   * after, the largest split R-hat of f(x) at 50 training rows, and the in-sample errors with the tests of the residuals or, for classification, the confusion matrix. A loaded model
   * has no in-sample information, as in R. `labels`: for classification, the names of the class whose probability is predicted and of the other
   * (R's levels coded 1 and 0; by default `classes[1]`, `classes[0]`, or "1" and "0"); `probRuleClass`: the class is predicted where its probability is above it (0.5).
   */
  summary(options?: { labels?: ArrayLike<Label> | null; probRuleClass?: number } & HeldOutData): string;
  /** The number of rows of the training data; 0 for a loaded model */
  readonly numRows: number;
  /**
   * The numbers of {@link summary}, unrounded, by the names of the list that R's `summary()` returns. Regression: `sig_sq_est`, `sigsq_mean`
   * (of a heteroskedastic model NaN, and then `noise_sd_min`, `noise_sd_median`, `noise_sd_max`:
   * the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows), `L1_err`, `L2_err`,
   * `rmse`, `PseudoRsq`, `normality_p_val`, `zero_mean_p_val`; classification: `confusion_matrix` (3 x 3: the actual classes in rows, the class whose probability is
   * predicted first, the shares of errors in the margins) and `misclassification_error`; `k` (mean and 95% interval) if it was sampled. What a loaded model does not
   * know is NaN or not there, as in R.
   */
  summaryValues(options?: { probRuleClass?: number } & HeldOutData): SummaryValues;
  /** R's `tidy()`: a record per feature, the most used first. type "trees" counts the trees that use the feature and not its splits. */
  tidy(options?: { type?: CountType }): { term: string; inclusion_proportion: number; count: number }[];
  /** R's `glance()`, one record about the model; NaN: not known, such as of a loaded model */
  glance(): Glance;
  /**
   * R's `check_assumption_homoskedasticity()`: tests of whether the noise of a regression has the same variance everywhere, as the model assumes. Small p-values say
   * that it has not; `heteroskedastic` of {@link bartMachineExtended} then models the variance. x is the training data; the model must have been fitted, not loaded.
   */
  checkAssumptionHomoskedasticity(x: Data, options?: HomoskedasticityOptions): Promise<AssumptionCheck>;
  /**
   * R's `check_assumption_independence()`: tests of whether the noise of the rows of a regression is independent, along the structures that are given (at least one).
   * Small p-values say that it is not. The model must have been fitted, not loaded.
   */
  checkAssumptionIndependence(options: IndependenceOptions): Promise<AssumptionCheck>;
  /**
   * The tests of R's `check_assumption_error_normality()` of the in-sample residuals of a regression that was fitted, not loaded: Shapiro and Wilk's of normal noise
   * (`shapiro_wilk`) and the t-test of a mean of zero (`t_test_mean_zero`).
   * The result has the normal QQ plot of the residuals as `figure`, unless `plot` is false.
   */
  checkAssumptionErrorNormality(options?: { plot?: boolean }): AssumptionCheck;
  /**
   * The posterior mean at each row: of the response or, for classification, of the probability of `classes[1]`. summarizePosteriorVia ("mean"), for a regression: "median" or
   * "mode" of the posterior draws instead, as in R. The three are close for these models; they can differ much for one of log(y) ({@link ExtendedModel.predict}).
   */
  predict(x: Data, options?: PredictOptions & { summarizePosteriorVia?: SummarizePosteriorVia }): Promise<Float64Array>;
  /** The label of each row: `classes[1]` where its probability is above `probRuleClass` (0.5) */
  predictClass(x: Data, options?: PredictOptions & { probRuleClass?: number }): Promise<Label[]>;
  /** R's `bart_machine_get_posterior()`: every posterior draw of f, or of the probability: rows x draws */
  bartMachineGetPosterior(x: Data, options?: PredictOptions): Promise<Matrix>;
  /** R's `calc_credible_intervals()`: the ends of central intervals (confLevel 0.95) for f, or for the probability: rows x 2 */
  calcCredibleIntervals(x: Data, options?: PredictOptions & { confLevel?: number }): Promise<Matrix>;
  /**
   * R's `calc_prediction_intervals()`: the ends of central intervals for a new response at each row, rows x 2 (regression). They are the exact quantiles of the posterior predictive distribution
   * or, with `numDrawsPerRow`, those of so many simulated responses.
   */
  calcPredictionIntervals(x: Data, options?: PredictOptions & { confLevel?: number; numDrawsPerRow?: number }): Promise<Matrix>;
  /**
   * R's `pd_plot()`: the average prediction over the rows of x if feature `j` (a name or number of `features`, from 0) had each of the values in all of them, and
   * its plot with a credible interval. For classification on the probit scale. R takes the quantiles {@link plots.PD_QUANTILES} of the feature as the values.
   */
  pdPlot(x: Data, j: string | number, values: ArrayLike<number>, options?: PdPlotOptions): Promise<PartialDependence>;
  /**
   * R's `bart_predict_for_test_data()`: the predictions for data whose response is known, and their errors. newY: the responses; for classification the labels of
   * `classes`, or 1 and 0 if the model has none (1 is the class whose probability is predicted). probRuleClass: as in {@link predictClass}. summarizePosteriorVia: as in
   * {@link predict}; the errors are those of these predictions.
   */
  bartPredictForTestData(
    newData: Data, newY: ArrayLike<Label>, options?: PredictOptions & { probRuleClass?: number; summarizePosteriorVia?: SummarizePosteriorVia },
  ): Promise<TestPredictions>;
  /** The depth of the deepest leaf of every tree: draws x trees */
  treeDepths(): Matrix<Int32Array>;
  /** The number of nodes of every tree: draws x trees */
  treeNumNodes(): Matrix<Int32Array>;
  /**
   * The record of the sampler: sigma^2 (regression) and the share of the trees whose proposal was accepted, after every iteration of every chain, the
   * burn-in included ((iterations + 1) x chains; the first row is the start). A model that was loaded has none: numIterations is 0 and both are null.
   */
  samplerRecord(): { numIterations: number; numChains: number; numBurnIn: number; thin: number; sigsqs: Matrix | null; acceptance: Matrix | null };
  /**
   * The model in the engine's format, which its versions for all languages read. It has the labels of the classes, as text, but not the
   * training data. version: by default that which holds all of the model, 3 for a classification with labels, else 2. 2 has compact trees, and 1 is the layout of
   * bartMachine 2.2, for programs that read only that; neither holds labels. Every version of this package reads all of them.
   */
  toBytes(options?: { version?: 1 | 2 | 3 }): Uint8Array;
  /** Writes `toBytes()` (of that version) to a file (Node). Labels that are not strings come back as strings, 1 as "1". */
  bartMachineSave(path: string, options?: { version?: 1 | 2 | 3 }): Promise<void>;
  /** Gives the memory of the model back now and not when the garbage collector gets to it. The model cannot be used afterwards. */
  free(): void;
}

/** Of {@link BartMachine.pdPlot} */
export interface PdPlotOptions extends PredictOptions {
  /** Of the interval in the plot (0.95) */
  confLevel?: number;
  /** Whether the result has the plot, as `figure` (true) */
  plot?: boolean;
}
/** Of {@link BartMachine.pdPlot} and {@link MulticlassModel.pdPlot} */
export interface PartialDependence<T = Matrix> {
  /** The values of the feature */
  values: Float64Array;
  /** The average predictions: values x draws and, of a model of three or more classes, x classes */
  averages: T;
  /** The plot, of three or more classes with a panel each; null with `plot: false` */
  figure: Figure | null;
}
/** Of {@link BartMachine.bartPredictForTestData}: of a regression `yHat`, `e` and the errors of {@link regressionErrors}; else `yHat`, `pHat` and those of {@link classificationErrors} */
export interface TestPredictions {
  /** The predictions of a regression, or the labels predicted */
  yHat: Float64Array | Label[];
  /** Classification: the probabilities of `classes[1]` */
  pHat?: Float64Array;
  /** Regression: newY - yHat */
  e?: Float64Array;
  L1_err?: number;
  L2_err?: number;
  rmse?: number;
  PseudoRsq?: number;
  counts?: [[number, number], [number, number]];
  misclassification_error?: number;
  brier_score?: number;
  log_loss?: number;
}

/** Of {@link ExtendedModel.bartPredictForTestData}, a quantile model's */
export interface QuantileTestPredictions {
  yHat: Float64Array;
  check_loss: number;
  PseudoR1: number;
  share_below: number;
  /** newY - yHat */
  e: Float64Array;
}

/** Test data for the held-out errors of `summary()` and `summaryValues()`: rows that the model was not fitted to (this is not checked) and their responses, for classes the
 * labels. The predictions are made before the function returns. Both or neither; not for a censored model. */
export interface HeldOutData {
  newData?: Data | null;
  newY?: ArrayLike<Label> | null;
  numThreads?: number;
}

/** The numbers of R's `summary()` by its names; which there are depends on the model */
export interface SummaryValues {
  version: string;
  pred_type: "regression" | "classification" | "ordinal" | "multiclass";
  /** What `rhat` is of: the largest split R-hat of f(x) at 50 training rows; NaN for a loaded model */
  rhat_of?: "f(x)";
  /** With test data (`newData`, `newY`): their rows and, regression, the RMSE and the coverage of the 95% prediction intervals, else the share misclassified and the Brier score */
  held_out_n?: number;
  held_out_rmse?: number;
  held_out_coverage?: number;
  held_out_misclassification_error?: number;
  held_out_brier_score?: number;
  /** With test data, a model of log(y): of how many rows a few extreme draws rule the mean, and so the RMSE */
  unreliable_means?: number;
  n: number;
  /** The number of features */
  p?: number;
  num_trees: number;
  num_burn_in: number;
  num_samples: number;
  num_chains?: number;
  rhat?: number;
  /** The sampling error of the mean prediction, as a share of the variance of the response; NaN with one chain, a censored response or a loaded model */
  sampling_error?: number;
  /** In seconds */
  time_to_build: number;
  [name: string]: string | number | boolean | Float64Array | Matrix | Label[] | undefined;
}
/** R's `glance()` */
export interface Glance {
  pred_type: "regression" | "classification" | "ordinal";
  nobs: number;
  num_predictors: number;
  num_trees: number;
  num_samples: number;
  num_chains: number;
  rhat: number;
  /** Regression, as `rmse` and `r.squared` */
  sigma?: number;
  rmse?: number;
  "r.squared"?: number;
  /** Of a quantile model, whose `sigma`, `rmse` and `r.squared` are NaN */
  quantile?: number;
  check_loss?: number;
  "pseudo.r1"?: number;
  /** Of a heteroskedastic model, whose `sigma` is NaN: the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows */
  noise_sd_min?: number;
  noise_sd_median?: number;
  noise_sd_max?: number;
  /** Classification and ordinal models */
  misclassification_error?: number;
}
/** The tests of an assumption about the noise */
export interface AssumptionCheck {
  /** A record per test, e.g. for `console.table()`. structure: of the tests of independence; df: NaN if the test has none; n: the rows used */
  table: { test: string; structure?: "order" | "groups" | "coordinates"; statistic: number; df?: number; p_value: number; n: number }[];
  /** The residuals that were tested, one per row of the training data */
  residuals: Float64Array;
  /** The fitted values, of the check of homoskedasticity */
  fitted?: Float64Array;
  /**
   * The plot of R's function: the normal QQ plot of the residuals, or the residuals against the fitted values. null with `plot: false`, not there for the check of
   * independence, which has no plot
   */
  figure?: Figure | null;
}
interface CheckOptions extends CallOptions {
  onProgress?: (share: number) => boolean | void;
  /** The trees of the BART models that some tests fit (20) */
  numTrees?: number;
  /** Of the random numbers of the check */
  seed?: number;
}
/** What the checks of a fitted model take besides their own options ({@link ModelChecks}) */
export interface ModelCheckOptions extends CallOptions {
  /** The share of the work that is done; returning false stops the check */
  onProgress?: (share: number) => boolean | void;
  /**
   * The folds of the training data, each of which is predicted by a model of the others: their number (5), or `Infinity` to leave out one row at a time. Without effect where
   * new data are given.
   */
  kFolds?: number;
  /** The fold of every training row, any whole numbers, instead of random ones */
  foldsVec?: ArrayLike<number>;
  /** Of the folds, the models of the folds and the simulated numbers; by default a fresh one */
  seed?: number;
}
interface PlotCheckOptions extends ModelCheckOptions {
  /** Of the intervals: 0.95, but of `checkCausalAssumptions` that of the model */
  confLevel?: number;
  /** Whether the result has R's plot, as `figure` or `figures` (true) */
  plot?: boolean;
}
/** Data that the model was not fitted to, instead of the folds of the training data */
export interface HeldOutRows {
  newData?: Data;
  /** The response of each row of newData; of a classification, ordinal or multiclass model the labels */
  newY?: ArrayLike<Label | null>;
  /** Count models: the exposure of each row, or one for all */
  newExposure?: ArrayLike<number> | number;
}
interface CensoredRows extends HeldOutRows {
  /** Models with censored responses: the upper end of each, `Infinity` for a right-censored one. By default all are observed. */
  newYUpper?: ArrayLike<number>;
}
/** Of {@link ModelChecks.checkCalibration} */
export interface CalibrationOptions extends PlotCheckOptions, CensoredRows {
  /** The bins of the histogram, or the points of each class (10) */
  numBins?: number;
  /** The groups by the size of the prediction, for the coverage in each (4); not of classes */
  numGroups?: number;
  /** The level of the prediction intervals whose coverage is given by group (0.9) */
  coverageLevel?: number;
}
/** Of {@link ModelChecks.logPredictiveDensity} */
export interface LogDensityOptions extends ModelCheckOptions, CensoredRows {}
/** A statistic that the engine has, or a function of the responses that gives a number */
export type Statistic = "mean" | "variance" | "skewness" | "min" | "max" | "share_zeros" | ((y: Float64Array) => number);
/** Of {@link ModelChecks.checkPosteriorPredictive} */
export interface PosteriorPredictiveOptions extends PlotCheckOptions {
  /** One or more statistics; an object gives them names, as `{ above: (y) => y.filter((v) => v > 2).length }`. By default R's choice for the kind of model. */
  statistics?: Statistic | Record<string, Statistic> | (Statistic | Record<string, Statistic>)[];
  /** Whether the responses are simulated from the model itself (the default) or, for each fold, from a model of the others */
  predictions?: "in_sample" | "out_of_fold";
  /** The sets of simulated responses (1000) */
  numDraws?: number;
}
/** Of {@link ModelChecks.checkSurvivalPredictions} */
export interface SurvivalCheckOptions extends PlotCheckOptions {
  /** Subjects that the model was not fitted to, with their times and whether each is of an event (1) or censored (0): all three or none */
  newData?: Data;
  newTime?: ArrayLike<number>;
  newEvent?: ArrayLike<number | boolean>;
  /** Increasing times at which the survival is compared; by default chosen from the data */
  times?: ArrayLike<number> | number;
  /** The groups of predicted risk (3) */
  numGroups?: number;
  /** Whether a regression with censored responses is of the logarithm of the time (true) */
  logScale?: boolean;
}
/** Of {@link ModelChecks.checkCausalAssumptions} */
export interface CausalCheckOptions extends PlotCheckOptions {
  /** The effect whose weights are used (`ATE`) */
  estimand?: "ATE" | "ATT" | "ATC";
  /** The propensity scores of the training rows, or `"model"` for those of the model's own; by default those given to the model, or else out of fold */
  propensity?: ArrayLike<number> | "model";
}
/** Of {@link ModelChecks.checkSystematicErrorRegions} */
export interface ErrorRegionOptions extends PlotCheckOptions, HeldOutRows {
  /** Other columns to search in, a row for each record; by default the columns of the model */
  searchIn?: Data;
  /** The splits that define a region, at most (2) */
  maxDepth?: number;
  /** The records of a region, at least; by default the larger of 10 and 5% of the records */
  minSize?: number;
  /** The sign flips of the test (199) */
  numSignFlips?: number;
}

/**
 * The result of a check of a fitted model ({@link ModelChecks}). Its tables are arrays of records, e.g. for `console.table()`, whose columns have R's names. NaN is R's NA. `String(check)`
 * (and `console.log` in Node) is what R prints of it.
 */
export class ModelCheck {
  protected constructor();
  /** The fold of each training row, from 1 as in R; only where folds were used */
  readonly folds?: Float64Array;
  /** What R prints, line for line, with `digits` significant digits (R's default: 3 of the checks of survival and causal models, 7 of the others) */
  text(digits?: number): string;
  toString(): string;
}
interface OneFigure {
  /** R's plot; null with `plot: false` */
  readonly figure: Figure | null;
  /** The same, also of a check that was made with `plot: false` */
  plot(): Figure;
}
interface CalibrationRow {
  test: string;
  statistic: number;
  /** NaN if the test has none */
  df: number;
  p_value: number;
  n: number;
}
/** Of a regression, a count or a hurdle model: whether the responses look like draws from their predictive distributions */
export interface CalibrationCheck extends ModelCheck, OneFigure {
  /** The tests; `level`: only of classes, the label that the row is of */
  readonly table: (CalibrationRow & { level?: string })[];
  /** The probability integral transform of each record: uniform for a calibrated model. This and the next three are not there for classes. */
  readonly pit?: Float64Array;
  /** Its histogram, with the interval in which a bin of a calibrated model is */
  readonly histogram?: { from: number; to: number; density: number; lower: number; upper: number }[];
  /** The share of the responses in their central prediction intervals, for the levels 0.01, ..., 0.99 */
  readonly coverage?: { level: number; coverage: number; lower: number; upper: number }[];
  /** The share of the responses in their prediction intervals of `coverageLevel`, in groups by the size of the held-out prediction, which is between `from` and `to` */
  readonly coverageByPrediction?: { from: number; to: number; n: number; coverage: number; lower: number; upper: number }[];
  /** Classes only: the points of the plot, mean predicted probability against observed share */
  readonly bins?: { level: string; predicted: number; observed: number; lower: number; upper: number; n: number }[];
  /** Classes only: for each label that is checked, the mean distance of the points from the diagonal */
  readonly calibrationError?: Record<string, number>;
  /** Classes only: the held-out probabilities, records x `levels` */
  readonly pHat?: Matrix;
  /** Classes only: the labels, the class whose probability is predicted first or those of an ordinal model from the lowest */
  readonly levels?: string[];
}
export interface LogPredictiveDensity extends ModelCheck {
  /** One record: the sum of the log densities of the held-out responses, its standard error, their mean and number */
  readonly table: { log_density: number; se: number; mean: number; n: number }[];
  readonly pointwise: Float64Array;
}
export interface PosteriorPredictiveCheck extends ModelCheck, OneFigure {
  /** A record per statistic: of the data, and of the simulated sets their mean and central interval */
  readonly table: { statistic: string; observed: number; mean: number; lower: number; upper: number; p_value: number; num_draws: number }[];
  /** Simulated sets x statistics */
  readonly replicated: Matrix;
}
export interface SurvivalCheck extends ModelCheck {
  readonly title: string;
  readonly summary: { measure: string; estimate: number; lower: number; upper: number }[];
  readonly riskGroups: { group: string | number; n: number; observed: number; expected: number; statistic: number; p_value: number }[];
  readonly brier: { time: number; brier: number; brier_km: number; scaled_brier: number }[];
  /** Predicted survival and that of Kaplan and Meier (`observed`), by group of risk and time */
  readonly curves: { group: string | number; time: number; predicted: number; observed: number; lower: number; upper: number; at_risk: number }[];
  /** The held-out survival, subjects x the times of `brier` */
  readonly survival: Matrix;
  /** null with `plot: false` */
  readonly figures: { brier: Figure; riskGroups: Figure } | null;
  plot(): { brier: Figure; riskGroups: Figure };
}
export interface CausalCheck extends ModelCheck {
  readonly title: string;
  /** The propensity scores of each arm; `outside`: beyond those of the other arm, `flagged`: left out by the model's rule of overlap */
  readonly overlap: { arm: string; n: number; effective_n: number; min: number; median: number; max: number; outside: number; flagged: number }[];
  readonly balance: {
    covariate: string; mean_treated: number; mean_control: number; difference: number; weighted_difference: number; variance_ratio: number; weighted_variance_ratio: number;
  }[];
  /** How strong an unmeasured confounder would have to be to explain the effect away */
  readonly sensitivity: {
    estimand: string; estimate: number; lower: number; upper: number; bias_estimate: number; bias_interval: number; strength_estimate: number; strength_interval: number;
  }[];
  readonly benchmarks: { covariate: string; difference: number; effect: number; bias: number }[];
  /** The score and the weight of each unit */
  readonly propensity: Float64Array;
  readonly weights: Float64Array;
  /** null with `plot: false` */
  readonly figures: { overlap: Figure; balance: Figure; sensitivity: Figure } | null;
  plot(): { overlap: Figure; balance: Figure; sensitivity: Figure };
}
export interface ErrorRegionCheck extends ModelCheck, OneFigure {
  readonly table: { region: string; n: number; mean_error: number; lower: number; upper: number; statistic: number; p_value: number; share_of_mse: number }[];
  /** The held-out error of each record */
  readonly errors: Float64Array;
  /** The region of each record: the row of `table`, from 1 as in R */
  readonly regionOfRecord: Float64Array;
}
export interface ExtrapolationCheck extends ModelCheck, OneFigure {
  /**
   * A record per new row: `flagged`, whether its dissimilarity is above the threshold (null: not known), `nearest`, the training row that is most like it, from 0 as JavaScript counts
   * (the printed text counts from 1, as R's), and `outside`, the columns whose values the training data do not reach
   */
  readonly table: { dissimilarity: number; flagged: boolean | null; nearest: number; outside: string }[];
  readonly threshold: number;
  /** The dissimilarity of each training row from the others */
  readonly training: Float64Array;
  /** The weight of each feature in the dissimilarity, its share of the splits */
  readonly weights: Record<string, number>;
}

/**
 * R's checks of a fitted model, which every class of models has: what a check does not support is a {@link BartError} that says why. `x` is the training data, which a model does not keep. It can
 * be null where new data are given. A loaded model does not know its response, so it can only be checked at new data (`checkCalibration`, `logPredictiveDensity`, `checkSystematicErrorRegions` and
 * `checkSurvivalPredictions`). All give R's numbers for the same seed. The rows are predicted out of fold, by models of the other folds, so a check takes about as long as `kFolds` fits.
 */
export interface ModelChecks {
  /**
   * R's `check_calibration()`: whether the predicted probabilities of classes, ordinal or not, are the shares that occur, or the predictive distributions of a regression, count or hurdle model
   * have the responses where they should. Small p-values speak against it.
   * The tests but `coverage` are averages over the records: prediction intervals that are too wide for small
   * predictions and too narrow for large ones can pass them. `coverage` and the table `coverageByPrediction` look
   * at groups of records by the size of the held-out prediction (4, `numGroups`): whether the 90% intervals
   * (`coverageLevel`) contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose
   * intervals follow the noise.
   */
  checkCalibration(x: Data | null, options?: CalibrationOptions): Promise<CalibrationCheck>;
  /** R's `log_predictive_density()`: the log density (or probability) of the held-out responses, to compare models of the same response. Larger is better. */
  logPredictiveDensity(x: Data | null, options?: LogDensityOptions): Promise<LogPredictiveDensity>;
  /** R's `check_posterior_predictive()` of a regression, count or hurdle model: statistics of the responses against those of responses that the model simulates. */
  checkPosteriorPredictive(x: Data, options?: PosteriorPredictiveOptions): Promise<PosteriorPredictiveCheck>;
  /**
   * R's `check_survival_predictions()` of a survival model, or of a regression with right-censored times (of their logarithm unless `logScale` is false): discrimination, Brier score, and the
   * predicted against the observed survival in groups of risk.
   */
  checkSurvivalPredictions(x: Data | null, options?: SurvivalCheckOptions): Promise<SurvivalCheck>;
  /** R's `check_causal_assumptions()` of a causal model or a causal forest: overlap, balance of the covariates, sensitivity to an unmeasured confounder. x: the covariates */
  checkCausalAssumptions(x: Data, options?: CausalCheckOptions): Promise<CausalCheck>;
  /** R's `check_systematic_error_regions()`: regions of the covariates where the model predicts too low or too high on average */
  checkSystematicErrorRegions(x: Data | null, options?: ErrorRegionOptions): Promise<ErrorRegionCheck>;
  /** R's `check_extrapolation()`: which rows of newData are unlike the training data, so that their predictions are extrapolations */
  checkExtrapolation(x: Data, newData: Data, options?: { plot?: boolean } & CallOptions): Promise<ExtrapolationCheck>;
}
export interface BartMachine extends ModelChecks {}
export interface MulticlassModel extends ModelChecks {}
export interface ExtendedModel extends ModelChecks {}
export interface WrapperModel extends ModelChecks {}
export interface BcfModel extends ModelChecks {}

export type HomoskedasticityTest = "breusch_pagan" | "white" | "bart";
/** Of {@link BartMachine.checkAssumptionHomoskedasticity} */
export interface HomoskedasticityOptions extends CheckOptions {
  /**
   * `breusch_pagan`: the squared residuals on the predictors, by least squares; `white`: on the fitted values and their squares; `bart`: a BART model of them, compared
   * with those of `numPermutations` permutations. By default all.
   */
  tests?: HomoskedasticityTest | HomoskedasticityTest[];
  /** `in_sample` (the default), or `out_of_fold` for those of models of `kFolds` (5) folds, which reject too often */
  residuals?: "in_sample" | "out_of_fold";
  kFolds?: number;
  /** The plot is of the residuals that were tested, against the fitted values that they are of (`yhats`, the default) or against the response (`ys`) */
  heteroPlot?: "yhats" | "ys";
  /** Whether the result has that plot, as `figure` (true) */
  plot?: boolean;
  /** 50 by default */
  numPermutations?: number;
}
export type IndependenceTest = "ljung_box" | "durbin_watson" | "bart_order" | "groups" | "bart_groups" | "morans_i" | "bart_coordinates";
/** Of {@link BartMachine.checkAssumptionIndependence} */
export interface IndependenceOptions extends CheckOptions {
  /** A number per row of the training data, by which they are sorted, such as the time: the tests `ljung_box`, `durbin_watson`, `bart_order` */
  order?: ArrayLike<number>;
  /** The group of each row, such as the person or the site: `groups` (the intraclass correlation), `bart_groups` */
  groups?: ArrayLike<Label>;
  /** Rows x dimensions, such as the place: `morans_i`, `bart_coordinates` */
  coordinates?: Matrix | ArrayLike<number>[] | number[];
  /** Some of these; by default every one that the structures allow */
  tests?: IndependenceTest | IndependenceTest[];
  /** Of the Ljung-Box test; by default the smaller of 10 and a fifth of the number of rows */
  maxLag?: number;
  /** The nearest neighbours of a row, for Moran's I (8) */
  kNeighbors?: number;
  /** Of the Durbin-Watson, the group and Moran's I tests (199) */
  numPermutations?: number;
  /** The permuted fits of each `bart_...` test (39) */
  bartPermutations?: number;
}

/** The version of the C++ engine, which is that of the R package it comes from */
export function engineVersion(): string;
/**
 * How the engine was compiled (R's `bart_machine_build_info()`): `kernels` is the vectorized version of the inner loops in use on this processor. Results do not depend on
 * any of it.
 */
export function bartMachineBuildInfo(): { version: string; compiler: string; openmp: boolean; kernels: string; fast_math: boolean };
/**
 * Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's `set_bart_machine_gpu()`): `"auto"` (the default)
 * for the best one there is, one of a vendor, or `"off"`, with which a process starts. It needs the GPU library, whose path is the environment variable
 * `BARTMACHINE_GPU_LIBRARY`; in a browser there is none. The CPU does the work whenever a GPU cannot: `bartMachineGpuStatus()` says why.
 */
export function setBartMachineGpu(gpu?: "auto" | "off" | "nvidia" | "amd" | "intel" | "apple"): void;
/** The GPU that predicted last, or `CPU` and why; before the first prediction, what would be used */
export function bartMachineGpuStatus(): string;
export interface GpuDevice {
  name: string;
  vendor: "nvidia" | "amd" | "intel" | "apple" | "other";
  backend: string;
  precision: "double" | "single";
  /** Part of the processor, which `"auto"` leaves out */
  integrated: boolean;
  /** In bytes */
  memory: number;
}
/** The GPUs that are found, best first; empty without the GPU library */
export function bartMachineGpuDevices(): GpuDevice[];
/**
 * Sums or means of the rows (`ofRows`) or the columns of a matrix (an array of numbers is one column), by the engine in plain double arithmetic and
 * index order: R's averages bit for bit. `skipNan`: NaN (and null) left out of the sums and counts; with none left a mean is NaN, a sum 0. The package averages with it.
 * @internal
 */
/** R's `bartMachineArr(bartMachine(x, y, ...), R = numModels)`: the model that {@link bartMachine} gives and `numModels - 1` more of the same data and
 * options with other trees (the engine's replicates, whose seeds follow from `seed`), bit for bit; {@link predictBartMachineArr} averages their
 * predictions as R's `predict()` of a `bartMachineArr`. `onProgress` is called for the first model, then for the others. */
export function bartMachineArr(x: Data, y: ArrayLike<Label>, numModels?: number, options?: FitOptions): Promise<BartMachine[]>;
/** The average of the predictions of several models at the rows of x, by the engine (R's `predict()` of a `bartMachineArr`): of the response
 * or, for classification, of the probability of `classes[1]`. The models must have the same columns (as models of the same data do) and be all
 * regressions or all classifications. */
export function predictBartMachineArr(models: BartMachine[], x: Data, options?: PredictOptions): Promise<Float64Array>;
/** The errors of predictions of y, by the engine, with the bits of R's (the in-sample errors of a model, `k_fold_cv`): the sum of the absolute
 * errors, the sum of their squares, the RMSE and the pseudo R^2 (1 - L2 / the sum of squares of y around its mean). */
export function regressionErrors(y: ArrayLike<number>, prediction: ArrayLike<number>): { L1_err: number; L2_err: number; rmse: number; PseudoRsq: number };
/** The errors of the probabilities of a class, by the engine, with the bits of R's (`k_fold_cv`, the confusion matrix of a model). `y`: true (or 1)
 * where the row is of the class whose probability `prob` is, false (0) otherwise; `probRuleClass`: the class is predicted where its probability is above
 * it (0.5). `counts`: actual by predicted, that class first. */
export function classificationErrors(
  y: ArrayLike<boolean | number>,
  prob: ArrayLike<number>,
  options?: { probRuleClass?: number },
): { counts: [[number, number], [number, number]]; misclassification_error: number; brier_score: number; log_loss: number };
/** The options of a model with their defaults, as the engine has them. null: not set. */
export function defaultOptions(): Required<ModelOptions>;
/** With `wait: false`, {@link bartMachine} resolves to a {@link BartMachineBuild}, of an {@link ExtendedModel} where it would make one. */
export function bartMachine(x: Data, y: ArrayLike<number>, options: ExtendedFitOptions & { wait: false } & ({ quantile: number } | { responseTransform: "log" } | { nonparametricErrors: true })): Promise<BartMachineBuild<ExtendedModel>>;
export function bartMachine(x: Data, y: ArrayLike<Label>, options: FitOptions & IllustrationOptions & { wait: false }): Promise<BartMachineBuild<BartMachine>>;
export function bartMachine(x: Data, y: ArrayLike<Label>, options: MulticlassFitOptions & { wait: false }): Promise<BartMachineBuild<BartMachine | MulticlassModel>>;
/** With `quantile`, {@link bartMachine} makes an {@link ExtendedModel} of that quantile of y, as {@link bartMachineExtended}. */
export function bartMachine(x: Data, y: ArrayLike<number>, options: ExtendedFitOptions & { quantile: number }): Promise<ExtendedModel>;
/** With `responseTransform: "log"`, {@link bartMachine} makes an {@link ExtendedModel} of log(y), as {@link bartMachineExtended}. */
export function bartMachine(x: Data, y: ArrayLike<number>, options: ExtendedFitOptions & { responseTransform: "log" }): Promise<ExtendedModel>;
/** With `nonparametricErrors: true` too */
export function bartMachine(x: Data, y: ArrayLike<number>, options: ExtendedFitOptions & { nonparametricErrors: true }): Promise<ExtendedModel>;
/**
 * Fits a BART model. y: numbers for a regression; strings or booleans with two values for a classification. With `seed` and `numChains` the model is the same
 * on every machine and for any number of threads.
 */
export function bartMachine(x: Data, y: ArrayLike<Label>, options?: FitOptions & IllustrationOptions & { wait?: true }): Promise<BartMachine>;
/** With more than two classes in y, {@link bartMachine} makes a {@link MulticlassModel}, as {@link bartMachineMulticlass}, and takes its options. */
export function bartMachine(x: Data, y: ArrayLike<Label>, options?: MulticlassFitOptions): Promise<BartMachine | MulticlassModel>;
/** A model of any kind: what {@link bartMachineLoad} and {@link fromBytes} give; `instanceof` tells which. */
export type AnyModel = BartMachine | MulticlassModel | CausalModel | SurvivalModel | RecurrentModel | HurdleModel | CountModel | ExtendedModel | BcfModel;
/**
 * A model from a file (in a browser: a URL) that `bartMachineSave`, this engine in another language or R's `bart_machine_save()` wrote, of any kind: a {@link BartMachine}
 * for a regression or classification (version 1 or 2 of the format), else the class of its kind. classes: the two labels of a classification, the one whose
 * probability is predicted last.
 */
export function bartMachineLoad(path: string, options?: { classes?: [Label, Label] }): Promise<AnyModel>;
/** A model from `toBytes()`, of any kind, as {@link bartMachineLoad} */
export function fromBytes(bytes: Uint8Array, options?: { classes?: [Label, Label] }): AnyModel;

// ---- Classification with three or more classes (bartMachine 2.3.0; R's bartMachine() with a factor of more than two levels)

/** Of {@link bartMachineMulticlass}; every option the engine's default when it is left out. */
export interface MulticlassFitOptions extends ModelOptions, CallOptions, VerboseOptions, WaitOptions {
  classification?: boolean;
  onProgress?: (share: number) => boolean | void;
  /** "probit_independent" (the default, as R's): a probit BART model per class, normalized; "sequential": binary models one after the other; "probit": the multinomial probit; "logit": multinomial logistic regression (Murray 2021), without `sampleK: true`, `numWarmStart` and `dispersedStarts` */
  multiclassMethod?: "sequential" | "probit_independent" | "probit" | "logit";
  /** sequential: the classes in the order of the binary models (all, or all but the last) */
  classOrder?: Label[];
  /** probit: the class whose utility is 0 (by default the last) */
  referenceClass?: Label;
  /** probit: the prior of the covariance of the utilities */
  gammaVariance?: number;
  phiDf?: number;
  phiScale?: number;
  /** probit: the normal vectors that simulate the probabilities of a prediction */
  numMc?: number;
}

/** Numbers with dimensions, column-major (the first index fastest) */
export interface Array3 {
  data: Float64Array;
  dims: [number, number, number];
}
/** Numbers with N dimensions, column-major (the first index fastest) */
export interface ArrayOf<T extends Float64Array | Int32Array | Uint8Array, N extends 3 | 4> {
  data: T;
  dims: N extends 3 ? [number, number, number] : [number, number, number, number];
}

/** Of {@link MulticlassModel.investigateVarImportance} */
export interface MulticlassImportance {
  features: string[];
  /** The class of every forest; for the sequential method "<class> vs later" */
  forests: string[];
  /** forests x features: the share of each feature among the splits of every forest */
  byForest: Matrix;
  /** The average share of each feature over the forests */
  mean: Record<string, number>;
  /** The average shares, largest first (R: investigate_var_importance) */
  figure(options?: { numVarPlot?: number }): Figure;
}

/** A model of three or more classes. The file holds the labels of the classes (as texts), so a loaded model has them. */
export class MulticlassModel {
  private constructor();
  static fromBytes(bytes: Uint8Array): MulticlassModel;
  /** The labels of the classes, in the order of the columns of the probabilities */
  readonly classes: readonly Label[];
  readonly columns: readonly { readonly name: string; readonly levels: readonly string[] | null }[];
  readonly features: readonly string[];
  /** "multiclass_sequential", "multiclass_probit_independent", "multiclass_probit" or "multiclass_logit" */
  readonly kind: string;
  readonly method: "sequential" | "probit_independent" | "probit" | "logit";
  readonly numClasses: number;
  readonly numSamples: number;
  /** Of every forest */
  readonly numTrees: number;
  /** The class of every forest, then the last class (sequential: the order of the binary models; probit: the classes of the utilities, then the reference) */
  readonly classOrder: Label[];
  /** probit: the class whose utility is 0; else null */
  readonly referenceClass: Label | null;
  /** What only fitting gives (empty after loading): p_hat_train, counts, misclassified, brier, log_loss, num_leaves_<f>, sigma22 (probit) */
  fitResults(): Results;
  /**
   * R's `summary()` (and `print()`) of the model, line for line: the method, the order of the classes or the reference class and the mean covariance
   * of the utilities, the size of the training data, the time it took and the in-sample confusion matrix. A loaded model has no in-sample
   * information, as in R.
   */
  summary(options?: HeldOutData): string;
  /** The numbers of {@link summary} by the names of the list that R's `summary()` returns, also `multiclass_method`, `classes` and `confusion_matrix` */
  summaryValues(options?: HeldOutData): SummaryValues;
  /**
   * R's `bart_machine_convergence_diagnostics()` of the number of leaves of every forest and of the probability of every class at rows of the training
   * data, with the options of {@link BartMachine.bartMachineConvergenceDiagnostics}. A loaded model has no record of its chains, which is an error.
   */
  bartMachineConvergenceDiagnostics(x?: Data | null, options?: ConvergenceOptions): Promise<ConvergenceDiagnostics>;
  /** probit: the covariance of the utilities of every kept draw ((K - 1) x (K - 1) x numSamples); else empty */
  covariances(): Float64Array;
  /** The posterior mean probability of each class: rows x classes */
  predict(x: Data, options?: PredictOptions): Promise<Matrix>;
  /** The most probable class of each row */
  predictClass(x: Data, options?: PredictOptions): Promise<Label[]>;
  /** R's `bart_machine_get_posterior()`: every draw of the probabilities: rows x numSamples x classes */
  bartMachineGetPosterior(x: Data, options?: PredictOptions): Promise<Array3>;
  /** R's `calc_credible_intervals()`: the ends of central intervals for each class probability: rows x 2 x classes */
  calcCredibleIntervals(x: Data, options?: PredictOptions & { confLevel?: number }): Promise<Array3>;
  /**
   * R's `pd_plot()`: the average probability of every class over the rows of x if feature `j` (a name or number of `features`, from 0) had each of the values in all
   * of them (`averages`: values x numSamples x classes), and its plot, a panel per class
   */
  pdPlot(x: Data, j: string | number, values: ArrayLike<number>, options?: PdPlotOptions): Promise<PartialDependence<Array3>>;
  /** R's `bart_predict_for_test_data()`: `yHat` (the most probable class of each row), `pHat` (rows x classes) and what {@link errors} gives. newY: labels of `classes` */
  bartPredictForTestData(newData: Data, newY: ArrayLike<Label>, options?: PredictOptions): Promise<{ yHat: Label[]; pHat: Matrix } & Record<string, Float64Array | Matrix | Label[]>>;
  /**
   * How much of the splits (type "trees": of the trees that use it) of every forest each feature gets, and the average over the forests (R:
   * investigate_var_importance of a multiclass model). R fits no other models here, unlike {@link investigateVarImportance}, so there is no standard deviation.
   */
  investigateVarImportance(options?: { type?: CountType }): MulticlassImportance;
  /** The errors of probabilities (rows x classes) for the classes y: counts (actual by predicted), misclassified, brier, log_loss */
  errors(y: ArrayLike<Label>, probabilities: Matrix | ArrayLike<number>): Results;
  /** The model as a file of the engine's format (version 3), which R and every language's package read */
  toBytes(): Uint8Array;
  /** R's `bart_machine_save()`: writes `toBytes()` to a file (Node) */
  bartMachineSave(path: string): Promise<void>;
  free(): void;
}

/** A model of three or more classes (R: bartMachine() with a factor of more than two levels). Numbers are classes too. */
export function bartMachineMulticlass(x: Data, y: ArrayLike<Label>, options: MulticlassFitOptions & { wait: false }): Promise<BartMachineBuild<MulticlassModel>>;
export function bartMachineMulticlass(x: Data, y: ArrayLike<Label>, options?: MulticlassFitOptions): Promise<MulticlassModel>;

// ---- The models built on the existing fits (bartMachine 2.3.0): R's bart_machine_causal(), bart_machine_survival(), bart_machine_competing_risks(),
// bart_machine_recurrent(), bart_machine_hurdle() and bart_machine_count()

/**
 * Results by the engine's names, which are R's where R has them: a Float64Array for a vector, a {@link Matrix} for a matrix (rows, then columns, column-major as
 * the C interface gives them).
 */
export type Results = Record<string, Float64Array | Matrix>;

/** What the fits of these models take besides {@link FitOptions}; `factorOrders` and `classification` are not taken. */
export interface WrapperFitOptions extends ModelOptions, CallOptions, VerboseOptions, WaitOptions {
  /** Called as for {@link bartMachine}; returning false stops the fit. */
  onProgress?: (share: number) => boolean | void;
  /** Of the intervals at fitting time (R's conf_level); 0.95 by default. */
  confLevel?: number;
  /** With `covPriorVec`, the weights of the columns the model adds: causal treatment (and propensity_score); survival time; recurrent time, num_previous, time_since. */
  addedWeights?: ArrayLike<number>;
}

/**
 * Of {@link bartMachineCausal}; every option of the engine's default when it is left out (`sparse`: false). The groups of `interactionConstraints` may name the columns that a
 * model adds ("treatment", "propensity_score"; "time"; "time", "num_previous", "time_since"), or number them after the covariates.
 * A covariate of numbers may have the name of such a column: it is called "x_<name>" in the features of the model, with a warning (`console.warn`), and new data keep the name. In
 * `interactionConstraints` the name is then the covariate, and the added column is given by its number.
 */
export interface CausalFitOptions extends WrapperFitOptions {
  /** y is 0/1 and the effects are differences of P(y = 1). */
  binary?: boolean;
  /** true (the default): a probit model of the treatment whose posterior mean becomes a covariate; false: none; or the propensity scores of the rows. */
  propensity?: boolean | ArrayLike<number>;
  /** Which units lack overlap (Hill and Su 2013): "sd" (the default) or "chisq". */
  overlapRule?: "sd" | "chisq";
  /** The cut of that rule; by default 1 for sd and 0.05 for chisq. */
  overlapCut?: number;
  /** Leave the units without overlap out of the averages. */
  excludeFlagged?: boolean;
  /** For display: the level of a binary response that is coded 1. */
  eventLevel?: string;
  /**
   * The sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
   * For observational studies with a numeric response and many covariates of which few are expected to matter; false by default. It cannot be combined with `sparse: false` or `addedWeights`.
   */
  sparseCovariatesOnly?: boolean;
}

/** Of {@link bartMachineSurvival}, {@link bartMachineCompetingRisks} and {@link bartMachineRecurrent} */
export interface EventFitOptions extends WrapperFitOptions {
  /** The grid has so many quantiles of the times; by default every distinct time. */
  numTimePoints?: number;
}

/** Of {@link bartMachineHurdle} */
export interface HurdleFitOptions extends WrapperFitOptions {
  /** Model the positive part on the log scale (the default: true). */
  logTransform?: boolean;
}

/** Of {@link bartMachineCount}, which takes no `sampleK: true`, `numWarmStart`, `dispersedStarts`, `q`, `nu`, `sSqY` or `sigSqEst` */
export interface CountFitOptions extends WrapperFitOptions {
  /** "poisson" (the default), or "negative_binomial" for counts that vary more: the variance is mean + mean^2 / kappa. */
  family?: "poisson" | "negative_binomial";
  /** A positive number per row, the time or the population that the counts are of; by default 1 each. */
  exposure?: ArrayLike<number>;
  /** The prior standard deviation of the logarithm of the rate; by default from the counts and `k`. */
  priorSd?: number;
  /** negative_binomial: kappa / (1 + kappa) ~ Beta(a, b); by default [5, 3]. */
  dispersionPrior?: ArrayLike<number>;
}

/** Of the predictions of these models */
export interface WrapperCallOptions extends PredictOptions {
  /** Of the intervals; by default that of the model. */
  confLevel?: number;
}

/** What the models built on the existing fits have in common. */
export class WrapperModel {
  protected constructor();
  /** A model of this class from its bytes (or a file of R's bart_machine_save()); a model of another kind is refused. */
  static fromBytes(bytes: Uint8Array): WrapperModel;
  /** "causal", "survival", "competing_risks", "recurrent", "hurdle" or "count" */
  readonly kind: string;
  /** The columns of the covariates: levels of a factor, null for numbers */
  readonly columns: readonly { readonly name: string; readonly levels: readonly string[] | null }[];
  /** The features of the covariates, which the forests split on besides the columns the model adds */
  readonly features: readonly string[];
  /** The forests by role: outcome, propensity (causal); event_1, ... (survival, competing risks); intensity (recurrent, count); zero, positive (hurdle) */
  readonly roles: readonly string[];
  readonly useMissingData: boolean;
  /** The posterior draws of each forest */
  readonly numSamples: number;
  /** The trees of each forest, by role */
  readonly numTrees: Record<string, number>;
  /** Of the intervals at fitting time (R's conf_level): the default of the predictions */
  readonly confLevel: number;
  /** What the file holds besides the forests: what R's print() and $estimates show (estimates, the grid of times, counts, settings) */
  summaryValues(): Results;
  /** The text that R prints, line for line */
  summary(): string;
  /**
   * What only fitting gives, at the rows of the training data (empty after loading). Causal: cate_draws, cate_mean, cate_sd, cate_lower, cate_upper, mu_0,
   * mu_1, sd_0, sd_1, sd_factual, sd_counterfactual, flagged, propensity. Survival and recurrent: the person-time records record_subject (from 0), record_time
   * (the position in the grid times, from 0), record_y and, for recurrent events, record_num_previous, record_time_since.
   */
  fitResults(): Results;
  /** The model as a file of version 3 of the engine's format, which R and every language's package read. */
  toBytes(): Uint8Array;
  /** R's `bart_machine_save()`: writes `toBytes()` to a file (Node) */
  bartMachineSave(path: string): Promise<void>;
  /** Gives the memory of the model back now. The model cannot be used afterwards. */
  free(): void;
}

/** Causal effects of a binary treatment (Hill 2011) */
export class CausalModel extends WrapperModel {
  static fromBytes(bytes: Uint8Array): CausalModel;
  /** R's $estimates: a column per name, a row for each of ATE, ATT and ATC */
  estimates(): { estimand: string[]; estimate: Float64Array; sd: Float64Array; lower: Float64Array; upper: Float64Array; n: Float64Array };
  /** R's `tidy()`: a record for each of ATE, ATT and ATC, with intervals of any level (by default that of the model) */
  tidy(options?: { confLevel?: number }): { term: string; estimate: number; "std.error": number; "conf.low": number; "conf.high": number; n: number }[];
  /**
   * R's `augment()`: a record per row of the data of the fit, x and treatment, which the model does not keep: the columns of x, then `.treatment`, `.fitted` (the mean of
   * the unit's own arm), `.mu_0`, `.mu_1`, `.cate`, `.cate_sd`, `.cate_lower`, `.cate_upper` and `.flagged` (no overlap). An error for a loaded model.
   */
  augment(x: Data, treatment: ArrayLike<number>): Record<string, Label | null | undefined>[];
  /**
   * The individual effects at the rows of x: cate_draws (rows x draws), cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1. newPropensity: the
   * scores of the rows, if the model was given scores (and only then).
   */
  predict(x: Data, options?: WrapperCallOptions & { newPropensity?: ArrayLike<number> }): Promise<Results>;
}

/** Discrete-time survival (Sparapani et al. 2016) or, with more than one type of event, competing risks */
export class SurvivalModel extends WrapperModel {
  static fromBytes(bytes: Uint8Array): SurvivalModel;
  /** The grid of times */
  readonly times: Float64Array;
  /** The number of types of event (1 for survival) */
  readonly numEvents: number;
  /**
   * The curves at the rows of x on the grid of K times: times; survival_mean, survival_lower, survival_upper (K x rows); incidence_mean, _lower, _upper (K x
   * rows * events, competing risks); rmst, median (rows x draws); median_estimate, median_lower, median_upper (Infinity where a curve stays above 1/2);
   * average_survival (K x draws), average_incidence, average_hazard (K x draws * events); rmst_mean, rmst_sd, rmst_lower, rmst_upper, average_rmst_mean, _sd,
   * _lower, _upper, rmst_horizon, average_survival_mean, _lower, _upper and, for competing risks, average_incidence_mean, _lower, _upper (K x events).
   * rmstHorizon: the end of the restricted mean survival time; by default the last grid time, and at most that.
   */
  predict(x: Data, options?: WrapperCallOptions & { rmstHorizon?: number }): Promise<Results>;
  /** The ratio of the average hazard of the type of event over the rows of newData1 to that over newData0 at each grid time and, last, over the grid: mean, median, lower, upper */
  bartMachineHazardRatio(newData1: Data, newData0: Data, options?: WrapperCallOptions & { event?: number }): Promise<Results>;
}

/** Recurrent events (Sparapani et al. 2020) */
export class RecurrentModel extends WrapperModel {
  static fromBytes(bytes: Uint8Array): RecurrentModel;
  readonly times: Float64Array;
  /**
   * For subjects with covariates x, the times of their events and the ends of their follow-up: per record record_subject (from 0), record_time (the
   * position in times, from 0), record_y,
   * record_num_previous, record_time_since, intensity_mean, _sd, _lower, _upper, cumulative_mean, _lower, _upper; per subject expected_draws (subjects x
   * draws), expected_mean, _sd, _lower, _upper.
   */
  predict(x: Data, eventTimes: ArrayLike<number>[], endTime: ArrayLike<number>, options?: WrapperCallOptions): Promise<Results>;
}

/** A two-part (hurdle) model of a response with zeros */
export class HurdleModel extends WrapperModel {
  static fromBytes(bytes: Uint8Array): HurdleModel;
  /**
   * mean, sd, lower, upper of E(y | x); pi_lower, pi_upper; prob_zero; positive_mean; with keepDraws also mean_draws and predictive_draws (rows x draws). seed:
   * of the predictive draws; by default the model's.
   */
  predict(x: Data, options?: WrapperCallOptions & { seed?: number; keepDraws?: boolean }): Promise<Results>;
}

/**
 * Poisson or negative binomial regression of counts with log-linear BART (Murray 2021). summaryValues() has base_rate (the overall rate), prior_sd (as used),
 * dispersion (the draws of kappa, none for Poisson) and, negative binomial, dispersion_mean, dispersion_lower and dispersion_upper; fitResults() dispersion_trace.
 */
export class CountModel extends WrapperModel {
  static fromBytes(bytes: Uint8Array): CountModel;
  readonly family: "poisson" | "negative_binomial";
  /**
   * mean, sd, lower, upper of the expected count; pi_lower, pi_upper, the prediction interval of a new count, from its exact predictive distribution (whole numbers, so
   * it covers at least confLevel); prob_zero, the probability that it is 0; with keepDraws also mean_draws (rows x draws). exposure: a positive number per
   * row or one for all; by default 1, so that the expected count is the rate.
   */
  predict(x: Data, options?: WrapperCallOptions & { exposure?: number | ArrayLike<number>; keepDraws?: boolean }): Promise<Results>;
}

/** Causal effects (R: bart_machine_causal()). treatment: 0 or 1 per row; y: the response (0/1 with `binary`). */
export function bartMachineCausal(x: Data, treatment: ArrayLike<number>, y: ArrayLike<number>, options: CausalFitOptions & { wait: false }): Promise<BartMachineBuild<CausalModel>>;
export function bartMachineCausal(x: Data, treatment: ArrayLike<number>, y: ArrayLike<number>, options?: CausalFitOptions): Promise<CausalModel>;
/** Survival (R: bart_machine_survival()). time: positive; event: 1 for an event, 0 for censored. */
export function bartMachineSurvival(x: Data, time: ArrayLike<number>, event: ArrayLike<number>, options: EventFitOptions & { wait: false }): Promise<BartMachineBuild<SurvivalModel>>;
export function bartMachineSurvival(x: Data, time: ArrayLike<number>, event: ArrayLike<number>, options?: EventFitOptions): Promise<SurvivalModel>;
/** Competing risks (R: bart_machine_competing_risks()). event: 0 for censored, else the type of event 1, ..., C (C at least 2). */
export function bartMachineCompetingRisks(x: Data, time: ArrayLike<number>, event: ArrayLike<number>, options: EventFitOptions & { wait: false }): Promise<BartMachineBuild<SurvivalModel>>;
export function bartMachineCompetingRisks(x: Data, time: ArrayLike<number>, event: ArrayLike<number>, options?: EventFitOptions): Promise<SurvivalModel>;
/** Recurrent events (R: bart_machine_recurrent()). eventTimes: per subject its event times, increasing; endTime: the end of its follow-up. */
export function bartMachineRecurrent(x: Data, eventTimes: ArrayLike<number>[], endTime: ArrayLike<number>, options: EventFitOptions & { wait: false }): Promise<BartMachineBuild<RecurrentModel>>;
export function bartMachineRecurrent(x: Data, eventTimes: ArrayLike<number>[], endTime: ArrayLike<number>, options?: EventFitOptions): Promise<RecurrentModel>;
/** A hurdle model (R: bart_machine_hurdle()). y: not negative, with zeros and at least 5 positive values. */
export function bartMachineHurdle(x: Data, y: ArrayLike<number>, options: HurdleFitOptions & { wait: false }): Promise<BartMachineBuild<HurdleModel>>;
export function bartMachineHurdle(x: Data, y: ArrayLike<number>, options?: HurdleFitOptions): Promise<HurdleModel>;
/** A model of counts (R: bart_machine_count()). y: whole numbers, not negative and not all 0. */
export function bartMachineCount(x: Data, y: ArrayLike<number>, options: CountFitOptions & { wait: false }): Promise<BartMachineBuild<CountModel>>;
export function bartMachineCount(x: Data, y: ArrayLike<number>, options?: CountFitOptions): Promise<CountModel>;

export interface Grid {
  k?: number[];
  q?: number[];
  nu?: number[];
  alpha?: number[];
  numTrees?: number[];
}
/** P: `Matrix`, or for an ordinal response {@link Array3} */
export interface CrossValidation<P = Matrix> {
  /** The combinations of hyperparameters */
  points: { [K in keyof Grid]?: number }[];
  /** rows x points: the predictions of models that did not see the row. Ordinal: rows x levels x points, the probabilities of the levels (R's `phat`) */
  predictions: P;
  /** The fold of every row, from 0 */
  folds: Int32Array;
  /**
   * Per point, by R's names: `L1_err`, `L2_err`, `rmse`, `PseudoRsq` or, for classification, `misclassification_error` (rounded to 3 decimals, as in R),
   * `brier_score`, `log_loss`; ordinal also `ranked_probability_score`; with `quantile` instead `check_loss`, `PseudoR1`, `share_below`; with lossFunction
   * "log_density" also `log_density`, the mean log predictive density of the responses on the scale of y (larger is better)
   */
  errors: Record<string, Float64Array>;
  /** Per point, the error that `best` minimizes: the RMSE, the check loss with `quantile` or that of `lossFunction` (minus `log_density`) */
  oosError: Float64Array;
  /** The point (from 0) with the smallest `oosError`, the first of ties; null if it is defined for none */
  best: number | null;
  /**
   * Classification: per point the 3 x 3 matrix that R prints: the actual classes in rows and the predicted in columns, in the order of
   * `confusionLabels`, and the shares of errors in the margins; ordinal: a row and a column more than there are levels. null for a regression.
   */
  confusionMatrices: Matrix[] | null;
  /** The class whose probability is predicted, then the other; ordinal: the levels from the lowest; null for a regression */
  confusionLabels: Label[] | null;
  /** With lossFunction "log_density", rows x points: the log predictive density of every response, on the scale of y; otherwise null */
  pointwiseLogDensity: Matrix | null;
  /** Of models of log(y) with the mean, by point: of how many rows a few extreme draws rule the prediction, and so the errors; otherwise null */
  unreliableMeans: Float64Array | null;
}
/** What the choice among classification models minimizes (R's loss_function) */
export type Loss = "brier" | "log" | "misclassification";
/**
 * The same for regression: "rmse" (the default), or "log_density", minus the mean log predictive density of the held-out responses on the scale of y, which
 * judges the whole predictive distribution and not only the mean. The models of the folds then have other seeds, as in R
 */
export type RegressionLoss = "rmse" | "log_density";
/** The same for an ordinal response, with the ranked probability score, the sum over the cutpoints of the Brier scores of P(y <= level), which is then the default */
export type OrdinalLoss = Loss | "rps";
/**
 * What makes a response ordinal in {@link kFoldCv}, {@link bartMachineCV}, {@link covImportanceTest}, {@link investigateVarImportance}, {@link interactionInvestigator},
 * {@link varSelectionByPermute} and {@link varSelectionByPermuteCv}: its levels, with the options of {@link bartMachineOrdinal}
 */
export interface OrdinalResponse extends PartOptions {
  /** The labels of y from the lowest to the highest, at least three, each of which occurs */
  levels: Label[];
  /** "probit" (the default) or "cloglog" */
  ordinalLink?: "probit" | "cloglog";
}
/**
 * Out-of-fold predictions and their errors (R's `k_fold_cv()`) for every combination of the values in the grid (the first name varying slowest), or for
 * every point of a list of points (e.g. to pair nu and q, as R's nu_q_cvs). foldsVec: the fold, 0, ..., kFolds - 1 (kFolds: 5), of every row; by
 * default at random. lossFunction ("brier"): what decides the best point of a classification; probRuleClass (0.5): the class is predicted where its probability is above
 * it. For a regression it is "rmse" (the default) or "log_density" ({@link RegressionLoss}), and heteroskedastic: true makes the standard deviation of the noise
 * depend on the predictors by a forest of numVarianceTrees (50) trees with the prior variancePriorSd (1.5), as in {@link bartMachineExtended}; nu and q have no effect then. As in R, the models of the folds of a regression have one chain unless numChains is given. {@link bartMachineCV} also builds the model with the best setting.
 * summarizePosteriorVia ("mean"), for a regression: what the prediction of a row is of its posterior draws, as in {@link BartMachine.predict}; the errors are those of these predictions.
 */
export function kFoldCv(
  x: Data,
  y: ArrayLike<Label>,
  grid?: Grid | { [K in keyof Grid]?: number }[],
  options?: FitOptions & { kFolds?: number; foldsVec?: ArrayLike<number>; lossFunction?: Loss | RegressionLoss; probRuleClass?: number; heteroskedastic?: boolean; numVarianceTrees?: number; variancePriorSd?: number; summarizePosteriorVia?: SummarizePosteriorVia },
): Promise<CrossValidation>;
/** Of an ordinal response: the grid has no nu and q, and lossFunction is "rps" by default */
export function kFoldCv(
  x: Data,
  y: ArrayLike<Label>,
  grid: Omit<Grid, "nu" | "q"> | { [K in "k" | "alpha" | "numTrees"]?: number }[] | undefined,
  options: OrdinalModelOptions & { kFolds?: number; foldsVec?: ArrayLike<number>; lossFunction?: OrdinalLoss },
): Promise<CrossValidation<Array3>>;
/** The options of the models of an ordinal response */
export type OrdinalModelOptions = Omit<FitOptions, "classification" | "positiveClass"> & OrdinalResponse;

/** Of {@link bartMachineCV}: R's arguments of `bartMachineCV()`; what is left out has the engine's default, which is R's. */
export interface CvOptions extends WaitOptions {
  /** Numbers of trees (50 and 200) */
  numTreesCvs?: ArrayLike<number>;
  /** Values of k (2, 3, 5; for classification 0.5, 1, 2, for "logit" 1, 2, 3.5, or only 2 if k is drawn) */
  kCvs?: ArrayLike<number>;
  /** Pairs of nu and q, for regression only ([3, 0.9], [3, 0.99], [10, 0.75]) */
  nuQCvs?: ArrayLike<readonly [number, number]>;
  /** Values of alpha (that of the options) */
  alphaCvs?: ArrayLike<number>;
  /** Values of numCuts, null or 0 for the values of the data (that of the options) */
  numCutsCvs?: ArrayLike<number | null>;
  /**
   * [false, true] compares a k that is drawn with the trees with the fixed values of k: one more setting for each combination of the others (sampleK is that
   * of the options). Not for more than two unordered classes; nor is sparseCvs
   */
  sampleKCvs?: ArrayLike<boolean>;
  /** [true, false] compares models with and without the sparse prior, twice the grid (sparse is that of the options) */
  sparseCvs?: ArrayLike<boolean>;
  /** 5 */
  kFolds?: number;
  /** The fold, 0, ..., kFolds - 1, of every row; by default at random, from the seed */
  foldsVec?: ArrayLike<number>;
  /** What is minimized: "brier" by default for classification, "rmse" for regression, or "log_density" there with both values of heteroskedasticCvs */
  lossFunction?: Loss | RegressionLoss;
  /** The probability above which the class is predicted, for the misclassification loss (0.5) */
  probRuleClass?: number;
  /** "grid" (the default) tries every combination; the others search between the smallest and the largest of the values */
  search?: "grid" | "random" | "halving" | "bayesopt";
  /** The work of a search, in settings (the size of the grid) */
  searchBudget?: number;
  /** The share of the burn-in and the samples that the models of the folds have (1) */
  cvChainShare?: number;
  /** Settings that differ in (nu, q) only share their models where that is accurate (true) */
  shareModels?: boolean;
}
/** Of {@link bartMachineCV} of a regression: the noise of the models. Give heteroskedastic or heteroskedasticCvs, not both */
export interface NoiseCvOptions {
  /**
   * [false, true] compares models with a constant variance of the noise with those of `heteroskedastic`, by lossFunction "log_density" unless another is given.
   * nu and q have no effect on the latter, so only the first pair of nuQCvs is tried with them
   */
  heteroskedasticCvs?: ArrayLike<boolean>;
  /** In all models the standard deviation of the noise depends on the predictors, by a forest of its own, as in {@link bartMachineExtended} */
  heteroskedastic?: boolean;
  /** The trees of that forest (50) */
  numVarianceTrees?: number;
  /** The prior of that forest, as in {@link bartMachineExtended} (1.5). Only if some of the models to try are heteroskedastic */
  variancePriorSd?: number;
}
/** What {@link bartMachineCV} gives: the model, and how its setting was chosen */
export interface CvFit<M = BartMachine | MulticlassModel | ExtendedModel> {
  /** Of all rows with the best setting: a model like any other */
  model: M;
  /**
   * The settings tried, in the order of their errors, the chosen one first (R's `cv_stats`), as columns: `k`, `nu`, `q`, `num_trees`, `oos_error`,
   * `percent_diff` (from the lowest; for "log_density", whose errors can have any sign, that of the exponentials), `alpha`, `num_cuts` (NaN: the values of the data), `share` (of the length of the chains that the error is from; only
   * settings with 1 are chosen), and with two values of `sampleKCvs`, `sparseCvs` or `heteroskedasticCvs` also `sample_k`, `sparse` or `heteroskedastic` (1 or 0). Of several classes: `k`, `num_trees`, `alpha`, `brier_score`, `log_loss`, `misclassification_error`, `oos_error`, `percent_diff`.
   */
  cvStats: Record<string, Float64Array>;
  /** The fold of every row, from 0 */
  folds: Int32Array;
  /**
   * Of a search, its trials in their order (R's `cv_trials`), as columns: `k`, `nu`, `q`, `alpha`, `num_trees`, `share`, `oos_error`, `round`, `num_cuts`;
   * null for a grid
   */
  cvTrials: Record<string, Float64Array> | null;
}
/** With `wait: false`, {@link bartMachineCV} resolves to a {@link BartMachineBuild}, whose `bartMachineWait` gives the {@link CvFit}. */
export function bartMachineCV(
  x: Data,
  y: ArrayLike<number>,
  options: CvFitOptions & CvOptions & IllustrationOptions & NoiseCvOptions & { responseTransform: "log" } & { wait: false },
): Promise<BartMachineBuild<CvFit<ExtendedModel>>>;
export function bartMachineCV(
  x: Data,
  y: ArrayLike<number>,
  options: CvFitOptions & CvOptions & IllustrationOptions & Omit<NoiseCvOptions, "heteroskedasticCvs"> & { heteroskedastic: true } & { wait: false },
): Promise<BartMachineBuild<CvFit<ExtendedModel>>>;
export function bartMachineCV(
  x: Data,
  y: ArrayLike<number>,
  options: CvFitOptions & CvOptions & IllustrationOptions & Omit<NoiseCvOptions, "heteroskedastic"> & { heteroskedasticCvs: ArrayLike<boolean> } & { wait: false },
): Promise<BartMachineBuild<CvFit<BartMachine | ExtendedModel>>>;
export function bartMachineCV(
  x: Data,
  y: ArrayLike<Label>,
  options: Omit<OrdinalModelOptions, "numTrees" | "k" | "nu" | "q"> & Omit<CvOptions, "nuQCvs" | "lossFunction"> & { lossFunction?: OrdinalLoss } & IllustrationOptions & { wait: false },
): Promise<BartMachineBuild<CvFit<ExtendedModel>>>;
export function bartMachineCV(x: Data, y: ArrayLike<number>, options: CvFitOptions & CvOptions & IllustrationOptions & { wait: false }): Promise<BartMachineBuild<CvFit<BartMachine>>>;
export function bartMachineCV(
  x: Data,
  y: ArrayLike<Label>,
  options: (CvFitOptions | Omit<MulticlassFitOptions, "numTrees" | "k" | "nu" | "q">) & CvOptions & IllustrationOptions & NoiseCvOptions & { wait: false },
): Promise<BartMachineBuild<CvFit>>;
/**
 * R's `bartMachineCV()`: tries settings of the hyperparameters by cross-validation and builds the model of all rows with the best one. The other options are
 * those of {@link bartMachine}, but for numTrees, k, nu and q, which are chosen here. A y of three or more classes gives a multiclass model (whose options it then
 * takes too), with a grid of numTreesCvs, kCvs and alphaCvs only. `responseTransform: "log"` gives an {@link ExtendedModel}; the errors are then those of log(y), as in R,
 * but "log_density" is of the density of y. With {@link NoiseCvOptions} the model is an {@link ExtendedModel} if the chosen one is heteroskedastic, else a {@link BartMachine}.
 */
export function bartMachineCV(
  x: Data,
  y: ArrayLike<number>,
  options: CvFitOptions & CvOptions & IllustrationOptions & NoiseCvOptions & { responseTransform: "log" },
): Promise<CvFit<ExtendedModel>>;
/** Every model is heteroskedastic */
export function bartMachineCV(
  x: Data,
  y: ArrayLike<number>,
  options: CvFitOptions & CvOptions & IllustrationOptions & Omit<NoiseCvOptions, "heteroskedasticCvs"> & { heteroskedastic: true },
): Promise<CvFit<ExtendedModel>>;
/** The chosen model may be heteroskedastic, an {@link ExtendedModel}, or not: ask with `instanceof` */
export function bartMachineCV(
  x: Data,
  y: ArrayLike<number>,
  options: CvFitOptions & CvOptions & IllustrationOptions & Omit<NoiseCvOptions, "heteroskedastic"> & { heteroskedasticCvs: ArrayLike<boolean> },
): Promise<CvFit<BartMachine | ExtendedModel>>;
/** Of an ordinal response: any search, without nuQCvs; lossFunction is "rps" by default, and with the link "cloglog" kCvs has one value, as its prior has no k */
export function bartMachineCV(
  x: Data,
  y: ArrayLike<Label>,
  options: Omit<OrdinalModelOptions, "numTrees" | "k" | "nu" | "q"> & Omit<CvOptions, "nuQCvs" | "lossFunction"> & { lossFunction?: OrdinalLoss } & IllustrationOptions,
): Promise<CvFit<ExtendedModel>>;
export function bartMachineCV(x: Data, y: ArrayLike<number>, options?: CvFitOptions & CvOptions & IllustrationOptions): Promise<CvFit<BartMachine>>;
export function bartMachineCV(
  x: Data,
  y: ArrayLike<Label>,
  options?: (CvFitOptions | Omit<MulticlassFitOptions, "numTrees" | "k" | "nu" | "q">) & CvOptions & IllustrationOptions & NoiseCvOptions,
): Promise<CvFit>;
/** The options of {@link bartMachine} that {@link bartMachineCV} does not choose */
export type CvFitOptions = Omit<FitOptions, "numTrees" | "k" | "nu" | "q">;

/** Pixels as a canvas takes them: `new ImageData(image.data, image.width, image.height)` */
export interface Image {
  /** Red, green, blue and alpha of every pixel, row by row from the top */
  data: Uint8ClampedArray;
  width: number;
  height: number;
}
export interface ImageSize {
  /** 800 by default; 50 to 20000 */
  width?: number;
  /** 600 by default, more for a check of a model with many panels */
  height?: number;
  /** Enlarges texts, marks and lines: 2 for screens of high density */
  scale?: number;
}
/**
 * A plot of this package: one of the figures of the R package, or several side by side. JavaScript has no graphics of its own, so the engine draws
 * them: `pixels()` for a canvas, `png()` for a file or an `<img>`.
 */
export class Figure {
  private constructor();
  /** What is drawn, an object per part: panels of layers with their titles and limits, for a plotting library (bindings/plot/README.md of the repository) */
  readonly description: object[];
  pixels(size?: ImageSize): Image;
  /** A PNG file of the pixels */
  png(size?: ImageSize): Uint8Array;
  /** Writes the PNG file (Node) */
  save(path: string, size?: ImageSize): Promise<void>;
}

/** The plots of the R package that show a model. Those of results are their `figure()`. */
export const plots: {
  /** The quantiles at which R's pd_plot evaluates a feature */
  readonly PD_QUANTILES: readonly number[];
  /**
   * How the sampler went (R: plot_convergence_diagnostics): sigma^2 by iteration (regression), the share of the proposals that were accepted, and the
   * numbers of nodes and the depths of the trees. A model that was loaded has no record of its sampler.
   */
  plotConvergenceDiagnostics(model: BartMachine, plots?: ("sigsqs" | "mh_acceptance" | "num_nodes" | "tree_depths")[]): Figure;
  /** The fitted against the actual values of a regression (R: plot_y_vs_yhat), with intervals and whether each covers the actual value */
  plotYVsYhat(
    model: BartMachine | ExtendedModel,
    x: Data,
    y: ArrayLike<number>,
    options?: CallOptions & { intervals?: "none" | "credible" | "prediction"; confLevel?: number; inSample?: boolean },
  ): Promise<Figure>;
  /** The posterior draws of sigma^2, or of sigma, with their mean and a credible interval (R: get_sigsqs(plot_hist = TRUE)) */
  sigsqsHistogram(model: BartMachine, options?: { confLevel?: number; sigma?: boolean }): Figure;
};

export interface VarImportance {
  features: string[];
  /** models x features: the share of each feature among the splits of every model */
  proportions: Matrix;
  mean: Record<string, number>;
  /** The standard deviation between the models */
  sd: Record<string, number>;
  /** The average shares with their standard errors, largest first (R: investigate_var_importance) */
  figure(options?: { numVarPlot?: number }): Figure;
}
/**
 * How much of the splits each feature gets, in several models of the data. numReplicates: 5; numTrees: 20, as few trees make the features compete;
 * type "trees": count the trees that use a feature and not its splits. Of an ordinal response ({@link OrdinalResponse}) linear covariates and random intercepts are no
 * features.
 * The proportions say how the trees use the features, not whether a feature matters: a factor has a proportion per
 * level (add them up for the column), and strong features take splits from the others. To ask whether a column
 * matters, use `covImportanceTest`.
 */
export function investigateVarImportance(
  x: Data,
  y: ArrayLike<Label>,
  options?: (FitOptions | OrdinalModelOptions) & { numReplicates?: number; type?: CountType },
): Promise<VarImportance>;

export interface Interactions {
  features: string[];
  /** features x features, upper triangle (the rest NaN): how often two features interact, on average over the models */
  mean: Matrix;
  sd: Matrix;
  numReplicates: number;
  /** The pairs that interact most (50 by default), with their standard errors (R: interaction_investigator) */
  figure(options?: { numVarPlot?: number }): Figure;
}
/** How often pairs of features are split on in the same tree, one below the other, in several models (numReplicates: 5) of few trees (numTrees: 20). */
export function interactionInvestigator(x: Data, y: ArrayLike<Label>, options?: (FitOptions | OrdinalModelOptions) & { numReplicates?: number }): Promise<Interactions>;

export interface RmseByNumTrees {
  /** The numbers of trees */
  treeCounts: number[];
  /** replicates x numbers of trees */
  rmses: Matrix;
  inSample: boolean;
  /** The average RMSE with its spread for every number of trees (R: rmse_by_num_trees) */
  figure(): Figure;
}
/**
 * The error of regressions with each of several numbers of trees (numTrees), on a share (holdoutShare: 0.3) of the rows that is held out at random or, with
 * inSample, on the training data. numReplicates: 4.
 */
export function rmseByNumTrees(
  x: Data,
  y: ArrayLike<number>,
  numTrees?: number[],
  options?: Omit<FitOptions, "numTrees"> & { numReplicates?: number; inSample?: boolean; holdoutShare?: number },
): Promise<RmseByNumTrees>;

export interface PermutationTest {
  /** Of the model to its training data: the pseudo R^2 or, for classification, the share misclassified; for three or more classes the Brier score, for an ordinal response the ranked probability score */
  fit: number;
  /** Of the models of permuted data (fewer after an early stop, `stopAlpha`) */
  permutedFits: Float64Array;
  /** (b + 1) / (number of permutations + 1), where b of them fit at least as well (after an early stop, the sequential p-value) */
  pValue: number;
  /** The fits of the permuted models and that of the model (R: cov_importance_test) */
  figure(options?: { title?: string }): Figure;
}
/**
 * Tests whether columns of the data (names or numbers from 0) matter for the response, given the others: their rows are permuted together. Without covariates the
 * response is permuted, which tests all of them. numPermutations: 100 by default. stopAlpha (R's `stop_alpha`; null: all permutations): stop early once so
 * many permutations fit at least as well that the p-value cannot fall below it (the sequential p-value of Besag and Clifford 1991); the result does not
 * depend on the number of threads.
 * This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value does
 * not say how much it matters: for that, compare the error out of sample (`kFoldCv`) with and without the column.
 */
export function covImportanceTest(
  x: Data,
  y: ArrayLike<Label>,
  options?: FitOptions & { covariates?: string | number | (string | number)[]; numPermutations?: number; stopAlpha?: number | null },
): Promise<PermutationTest>;
/** With three or more classes in y, whose fits are in-sample multiclass Brier scores; every permutation is done (no `stopAlpha`), as in R. */
export function covImportanceTest(
  x: Data,
  y: ArrayLike<Label>,
  options?: MulticlassFitOptions & { covariates?: string | number | (string | number)[]; numPermutations?: number },
): Promise<PermutationTest>;
/** Of an ordinal response: the fits are in-sample ranked probability scores; the covariates can also be linear ones and the column of the random intercepts. */
export function covImportanceTest(
  x: Data,
  y: ArrayLike<Label>,
  options: OrdinalModelOptions & { covariates?: string | number | (string | number)[]; numPermutations?: number; stopAlpha?: number | null },
): Promise<PermutationTest>;

/**
 * The residuals of the least-squares regression of y on the model matrix of x ({@link dummifyData}), as R's `linearity_test()` takes them: NaN for
 * rows with missing values, which the regression leaves out.
 */
export function olsResiduals(x: Data, y: ArrayLike<number>): Float64Array;
/**
 * R's `linearity_test(X = x, y = y)`: whether y depends on x beyond a linear model. BART is fitted to the residuals of the least-squares regression
 * ({@link olsResiduals}), and its pseudo R^2 is compared with those of models of numPermutations (100) null draws of them, as in the omnibus
 * {@link covImportanceTest} (stopAlpha as there).
 *
 * The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage), and
 * gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random sign
 * does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not (the wild
 * bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire 2008;
 * re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the leverages;
 * strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5% in 5% (n = 100)
 * and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%. A regression only; neither x nor y may have missing values.
 */
export function linearityTest(
  x: Data,
  y: ArrayLike<number>,
  options?: Omit<FitOptions, "classification" | "positiveClass"> & { numPermutations?: number; stopAlpha?: number | null },
): Promise<PermutationTest>;
/**
 * R's `dummify_data()`: the matrix the trees of a model of x with these options split on (rows x features: an indicator per level of a factor and,
 * with `useMissingData` and `missingIndicators`, the indicators of missing values; NaN where a value is missing), and the names of its columns (the
 * model's `features`).
 */
export function dummifyData(x: Data, options?: ModelOptions & { classification?: boolean }): { matrix: Matrix; features: string[] };

export interface SelectedVariables {
  /** The average share of the splits on every feature */
  inclusionProportions: Record<string, number>;
  /** The features chosen by the local rule, the least strict one */
  local: string[];
  /** By the global max rule, the strictest */
  globalMax: string[];
  /** By the global SE rule */
  globalSe: string[];
  /** What the share of each feature must exceed to be chosen by the local rule */
  localCutoffs: Record<string, number>;
  globalMaxCutoff: number;
  globalSeCutoffs: Record<string, number>;
  /** The shares with what they must exceed, by the local and by the global rules (R: var_selection_by_permute) */
  figure(options?: { numVarPlot?: number }): Figure;
}
export interface SelectionOptions extends WorkOptions {
  /** Models whose shares of the splits are averaged (10) */
  numReplicates?: number;
  /** 100 */
  numPermutations?: number;
  /** Few trees make the features compete (20) */
  numTrees?: number;
  /** The level (0.05), which needs at least 1 / alpha - 1 permutations */
  alpha?: number;
  /**
   * The options of the models; for an ordinal response with its `levels` and the others of {@link OrdinalResponse}. The selection is then among the features of the trees
   * (linear covariates and random intercepts are in every model), and the models have, as in R, one chain per thread, so the result depends on `numThreads`.
   */
  model?: ModelOptions | (ModelOptions & OrdinalResponse);
}
/**
 * Chooses the features that are split on more often than if the response had nothing to do with them (Bleich et al. 2014).
 *
 * As in R, the models have one chain for a regression and one per thread for a classification, whatever `numChains` says, at most 250
 * iterations of burn-in and at least 100 samples; so the result for a classification depends on `numThreads`, also with a seed.
 * The models always have uniform split probabilities, so `sparse` in `model` is ignored: the sparse prior piles the splits of every
 * model, null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.
 *
 * How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
 * (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's
 * function with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records
 * the weakest useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the
 * useful features and in classification 40-65%, where the local rule found 60-90%. The error rates kept to `alpha` in every setting. This
 * is a property of the procedures, not of their implementation (run with the models of the R package dbarts they found the same): the
 * global rules guard against any false selection, which costs power for weak effects, so the local rule is the one to use when weak
 * effects matter.
 * Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take most of the
 * splits, push the others below their own proportions under permuted responses, however much they matter; and every
 * level of a factor is judged by itself. To ask whether a column matters, use `covImportanceTest`.
 */
export function varSelectionByPermute(x: Data, y: ArrayLike<Label>, options?: SelectionOptions): Promise<SelectedVariables>;

/** The rules of {@link varSelectionByPermute} */
export type SelectionRule = "local" | "globalMax" | "globalSe";
export interface SelectedVariablesCv {
  /** The rule whose features predict best out of fold */
  bestMethod: SelectionRule;
  /** The features that this rule selects from all rows, in the order of their names (possibly none) */
  importantVarsCv: string[];
  /** Per rule and fold: the squared errors or, for classification, the number of rows misclassified */
  errorByMethod: Record<SelectionRule, Float64Array>;
  /** The fold of every row, from 0 */
  folds: Int32Array;
  /** The average share of the splits on every feature, of all rows */
  inclusionProportions: Record<string, number>;
  /** Per rule, the features it selects from all rows */
  selected: Record<SelectionRule, string[]>;
}
/** Of {@link varSelectionByPermuteCv}: numReplicates is 5 here */
export interface SelectionCvOptions extends SelectionOptions {
  /** 5 */
  kFolds?: number;
  /** The fold, 0, ..., kFolds - 1, of every row; by default at random, from the seed */
  foldsVec?: ArrayLike<number>;
  /** The trees of the models that predict the left-out rows from the selected features (50) */
  numTreesFinal?: number;
  /** The probability above which a class is predicted (0.5) */
  probRuleClass?: number;
}
/**
 * R's `var_selection_by_permute_cv()`: which of the three rules of {@link varSelectionByPermute} selects the features that predict best out of fold, and what that
 * rule selects from all rows. As in R, the models that select have one chain for a regression and one per thread for a classification, whose result
 * therefore depends on `numThreads`; for an ordinal response too, whose rules are compared by the ranked probability score.
 */
export function varSelectionByPermuteCv(x: Data, y: ArrayLike<Label>, options?: SelectionCvOptions): Promise<SelectedVariablesCv>;

// ---- Models whose sampler does more than the trees (bartMachine 2.3.0): R's bartMachine() with linear_covariates, random_intercepts, censored / y_upper,
// heteroskedastic, or an ordered factor; and Bayesian causal forests, R's bart_machine_bcf()

/** Of {@link bartMachineExtended} and {@link bartMachineOrdinal}: the parts of the model besides the trees */
export interface PartOptions {
  /** Names of numeric columns that enter linearly; the trees do not split on them */
  linearCovariates?: string | ArrayLike<string>;
  /** The name of a column of strings whose levels have random intercepts; the trees do not split on it either */
  randomIntercepts?: string;
}
/** Of {@link bartMachineExtended} */
export interface ExtendedFitOptions extends ModelOptions, WorkOptions, PartOptions, IllustrationOptions, WaitOptions {
  /** Whether the response of each row is right censored: it is then at least y */
  censored?: ArrayLike<boolean | number>;
  /** Instead, the response of each row lies between y and this: equal where it is observed exactly, Infinity where it is right censored */
  yUpper?: ArrayLike<number>;
  /** The standard deviation of the noise depends on the predictors, by a forest of its own */
  heteroskedastic?: boolean;
  /** The trees of that forest (50) */
  numVarianceTrees?: number;
  /**
   * How much the standard deviation s(x) of the noise may vary a priori: the prior standard deviation of log s^2(x), from 0.01 to 10 (1.5). With a probability of about
   * 95% s(x) is a priori within a factor of exp(variancePriorSd) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75. Heteroskedastic models only
   */
  variancePriorSd?: number;
  /** For two classes: the probability above which the class is predicted in the confusion matrix of the summary (0.5) */
  probRuleClass?: number;
}
/** Of {@link bartMachineOrdinal} */
export interface OrdinalFitOptions extends ModelOptions, CallOptions, VerboseOptions, PartOptions, IllustrationOptions, WaitOptions {
  onProgress?: (share: number) => boolean | void;
  /** "probit" (the default), or the cumulative complementary log-log link, which takes neither a linear part nor random intercepts */
  ordinalLink?: "probit" | "cloglog";
}
/** Of the predictions of an {@link ExtendedModel} */
export interface ExtendedPredictOptions extends PredictOptions {
  /** Of the intervals (0.95) */
  confLevel?: number;
  /** Also the draws */
  keepDraws?: boolean;
  /**
   * Of a regression: what `y_hat` is of the posterior draws of a row ("mean"). For a model of log(y) whose noise depends on the predictors (`responseTransform: "log"`,
   * `heteroskedastic: true`) use "median": a few extreme draws can make the mean far too large. `unreliable_means`, of a model of log(y) with "mean", is the number of rows where
   * they do; with `verbose` R's warning says so.
   */
  summarizePosteriorVia?: SummarizePosteriorVia;
}

/**
 * A model whose sampler does more than the trees, made by {@link bartMachineExtended}, {@link bartMachineOrdinal}, {@link bartMachineLoad} or {@link fromBytes}. New data are as for
 * {@link BartMachine}, with every column of the training data, also those of the linear part and the random intercepts; a loaded
 * model that has either needs them by name. A group that the training data did not have gets the intercept 0, and the variance of the intercepts as further noise.
 */
export class ExtendedModel {
  private constructor();
  static fromBytes(bytes: Uint8Array): ExtendedModel;
  /** The most specific part, in this order; the parts can be combined: see the other properties */
  readonly kind: "quantile" | "log_response" | "ordinal" | "nonparametric_errors" | "heteroskedastic" | "random_intercepts" | "linear_part" | "censored";
  /** Whether the response has two classes; an ordinal model is none */
  readonly classification: boolean;
  readonly ordinal: boolean;
  readonly censored: boolean;
  readonly heteroskedastic: boolean;
  /**
   * Whether it is a model of log(y) (`responseTransform: "log"`): the predictions, their draws and the intervals are on the scale of y; the standard deviation of the
   * noise, the linear part, {@link trees}, the in-sample mean and the summary are on that of log(y)
   */
  readonly logResponse: boolean;
  /**
   * The probability of the quantile that a model with `quantile` is of, which the predictions, their draws and the credible intervals are then of; null for the others. The
   * sigma^2 of its {@link trees} is the variance of the working (asymmetric Laplace) errors, not that of the noise.
   */
  readonly quantile: number | null;
  /**
   * Whether the errors are a Dirichlet-process mixture of normals (`nonparametricErrors: true`). `mean` of the predictions is then E(y | x), in every draw f(x) plus the
   * mean of the errors; the prediction intervals are quantiles of the mixture; and the variance of the errors is where sigma^2 is for normal errors
   */
  readonly nonparametricErrors: boolean;
  /** The number of posterior draws */
  readonly numSamples: number;
  /**
   * The labels of an ordinal model, from the lowest, or the two of a classification, that whose probability is predicted last (of a loaded model as strings);
   * null for a regression
   */
  readonly classes: readonly Label[] | null;
  readonly linearCovariates: readonly string[];
  /** The column whose levels have random intercepts, or null */
  readonly randomIntercepts: string | null;
  /** Its levels */
  readonly groups: readonly string[];
  /** The columns that new data need: the levels of a factor, null for numbers */
  readonly columns: readonly { readonly name: string; readonly levels: readonly string[] | null }[];
  /**
   * The trees as a model of their own, for what is asked about trees: features, split counts and shares, tree depths, the draws of sigma^2, the record of the
   * sampler. Its predictions leave the other parts of the model out.
   */
  trees(): BartMachine;
  /**
   * R's `bart_machine_convergence_diagnostics()`, with the options of {@link BartMachine.bartMachineConvergenceDiagnostics}. f(x) is that of the whole model, with
   * the linear part and the random intercepts (x needs their columns), unlike that of {@link trees}: the latent mean of an ordinal model, and on the scale of
   * log(y) for a model of log(y), which the result `log_response` (1 or 0) says.
   * The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
   * the printed line says; look at that of f(x).
   */
  bartMachineConvergenceDiagnostics(x?: Data | null, options?: ConvergenceOptions): Promise<ConvergenceDiagnostics>;
  /**
   * R's `get_linear_part()`, what the model has of: `beta` (numSamples x linear covariates, per unit of each), `random_intercepts` (numSamples x groups) and
   * `tau_sq` (numSamples, their variance), on the scale of the response or, for classes, the probit scale
   */
  getLinearPart(): Results;
  /** R's `get_cutpoints()`: the draws of the cutpoints of an ordinal model, numSamples x (levels - 1) */
  getCutpoints(): Matrix;
  /**
   * R's `get_error_density()` of a model with `nonparametricErrors`: the density of the errors y - E(y | x), on the scale of the response: `grid` (as given; by default 201
   * equally spaced points between the 0.001 and the 0.999 quantile of an error), `density` (its posterior mean, the predictive density of an error), `intervals` (points x 2,
   * its credible intervals of level confLevel, 0.95), `density_posterior_samples` (points x numSamples), and by draw `num_clusters` and `concentration`
   */
  getErrorDensity(options?: CallOptions & { grid?: ArrayLike<number> | null; confLevel?: number }): Promise<Results>;
  /** What only fitting gives (empty after loading): `in_sample_mean`; ordinal also `class_probs`, `class` (from 0), `misclassification_error` */
  fitResults(): Results;
  /** R's `summary()` (and `print()`) of the model, line for line. With `verbose` R's warning says if a few extreme draws rule some of the means of a model of log(y), and so the held-out RMSE */
  summary(options?: HeldOutData & { verbose?: boolean }): string;
  /** The numbers of {@link summary}, as {@link BartMachine.summaryValues}. An ordinal model has no `rhat` and no `sampling_error`, and its `misclassification_error` is not rounded. */
  summaryValues(options?: HeldOutData & { verbose?: boolean }): SummaryValues;
  /** R's `tidy()` of the trees, as {@link BartMachine.tidy} */
  tidy(options?: { type?: CountType }): { term: string; inclusion_proportion: number; count: number }[];
  /** The tests of R's `check_assumption_error_normality()` of a regression, as {@link BartMachine.checkAssumptionErrorNormality} */
  checkAssumptionErrorNormality(options?: { plot?: boolean }): AssumptionCheck;
  /** R's `glance()`, as {@link BartMachine.glance} */
  glance(): Glance;
  /**
   * At the rows of x: `mean` (the response, the probability of `classes[1]`, or the latent mean of an ordinal model) and its credible interval `lower`, `upper`.
   * Regression: `y_hat`, the prediction, which is the mean unless `summarizePosteriorVia` says otherwise; `prediction_lower`, `prediction_upper`, the interval of a new response, and `sd_mean`, the posterior mean of the standard deviation of the
   * noise; a quantile model has none of these three: for an interval that contains a new response with probability 0.9, fit two models, with `quantile` 0.05 and 0.95, and
   * take the predictions of both. Ordinal: `class_probs` (rows x levels) and `class` (the most probable level, from 0). With `keepDraws` also `draws` (rows x numSamples), `sd_draws`
   * (regression, the same shape) and `class_draws` (ordinal, rows x (numSamples * levels), level after level).
   */
  predict(x: Data, options?: ExtendedPredictOptions): Promise<Results>;
  /**
   * R's `bart_predict_for_test_data()` of a quantile model: `yHat`, the predicted quantiles, and `e`, newY - yHat; `check_loss`, the mean check loss; `PseudoR1`, 1 minus its
   * ratio to that of the sample quantile of newY; `share_below`, the share of the responses at most their prediction. The errors of the other models are those of
   * {@link summaryValues} with newData and newY.
   */
  bartPredictForTestData(newData: Data, newY: ArrayLike<number>, options?: PredictOptions & { summarizePosteriorVia?: SummarizePosteriorVia }): Promise<QuantileTestPredictions>;
  /**
   * R's `bart_machine_get_sd_posterior()`: the posterior draws of the standard deviation of the noise of a heteroskedastic model at each row, rows x numSamples. Their
   * mean over the draws is R's `sd_hat`.
   * This is the noise of such a model, whose sigsq is a constant. The summary prints the smallest,
   * largest and median posterior mean of it over the training rows.
   */
  bartMachineGetSdPosterior(newData: Data, options?: PredictOptions): Promise<Matrix>;
  /** The label of each row: the most probable level of an ordinal model or, for two classes, `classes[1]` where its probability is above `probRuleClass` (0.5) */
  predictClass(x: Data, options?: PredictOptions & { probRuleClass?: number }): Promise<Label[]>;
  /**
   * R's `pd_plot()` of an ordinal model: the average probability of every level over the rows of x if `j` had each of the values in all of them (`averages`: values x
   * draws x levels), the same of the latent mean (`latent`: values x draws), whose larger values mean higher levels, and the plot of the probabilities, a panel per
   * level. j: a feature of {@link trees} (its name or number), or the name of one of the {@link linearCovariates}.
   */
  pdPlot(x: Data, j: string | number, values: ArrayLike<number>, options?: PdPlotOptions): Promise<PartialDependence<Array3> & { latent: Matrix }>;
  /**
   * R's `bart_machine_aft_survival()`: the survival curves of a censored model of a time (an accelerated failure time model) at increasing times. logScale (true):
   * the response of the model is the logarithm of the time; rmstHorizon: the end of the restricted mean survival time (the last of the times). The names are those of
   * {@link SurvivalModel.predict}: `times`; `survival_mean`, `_lower`, `_upper` (times x rows); `median_estimate`, `_lower`, `_upper`, `rmst_mean`, `_sd`, `_lower`,
   * `_upper` (per row); `average_rmst_mean`, ...; `rmst_horizon`; `average_survival_mean`, `_lower`, `_upper` (per time); with `keepDraws` also `median` and `rmst`
   * (rows x numSamples).
   */
  bartMachineAftSurvival(x: Data, times: ArrayLike<number>, options?: ExtendedPredictOptions & { logScale?: boolean; rmstHorizon?: number }): Promise<Results>;
  /** The model as a file of the engine's format (version 3), which R and every language's package read */
  toBytes(): Uint8Array;
  /** R's `bart_machine_save()`: writes `toBytes()` to a file (Node) */
  bartMachineSave(path: string): Promise<void>;
  free(): void;
}
/**
 * R's `bartMachine()` with a linear part, random intercepts, a censored response or heteroskedastic noise. The parts can be combined, but censoring and
 * heteroskedastic noise need a regression. At least one must be given. `covPriorVec` and `interactionConstraints` are on all columns of x; the constraints
 * must not name one that the trees do not split on.
 */
export function bartMachineExtended(x: Data, y: ArrayLike<Label>, options: ExtendedFitOptions & { wait: false }): Promise<BartMachineBuild<ExtendedModel>>;
export function bartMachineExtended(x: Data, y: ArrayLike<Label>, options?: ExtendedFitOptions): Promise<ExtendedModel>;
/**
 * A model of an ordinal response with three or more levels (R's `bartMachine()` with an ordered factor). levels: the labels from the lowest to the highest, each
 * of which must occur in y.
 */
export function bartMachineOrdinal(x: Data, y: ArrayLike<Label>, levels: Label[], options: OrdinalFitOptions & { wait: false }): Promise<BartMachineBuild<ExtendedModel>>;
export function bartMachineOrdinal(x: Data, y: ArrayLike<Label>, levels: Label[], options?: OrdinalFitOptions): Promise<ExtendedModel>;

/** Of {@link bartMachineBcf}. The options of {@link bartMachine} are those of mu, with R's defaults of this model: 200 trees, 500 iterations of burn-in, 1000 samples. */
export interface BcfFitOptions extends ModelOptions, CallOptions, VerboseOptions, WaitOptions {
  onProgress?: (share: number) => boolean | void;
  /** The propensity scores of the rows; by default a probit model of the treatment estimates them */
  propensity?: ArrayLike<number>;
  /** The trees of the effect (50) */
  numEffectTrees?: number;
  /** The prior of these trees: 0.25, 3 and 2 */
  effectAlpha?: number;
  effectBeta?: number;
  effectK?: number;
  /** Which units lack overlap, for the averages, as of {@link bartMachineCausal} */
  overlapRule?: "sd" | "chisq";
  overlapCut?: number;
  /** Leave the units without overlap out of the averages */
  excludeFlagged?: boolean;
  /** Of the intervals at fitting time (0.95) */
  confLevel?: number;
  /**
   * true (the default): missing values of a covariate are imputed. Each covariate that has some is predicted from the other covariates by a {@link bartMachine} model of the rows that have
   * it, a number by its posterior mean and a factor by its most probable level; never from the treatment or the response, which would bias the effects. These models also impute new data.
   * The uncertainty of the imputed values is not part of that of the effects. They are in the model, not in its file: a model that was loaded needs new data without missing values.
   * false: missing values are an error.
   */
  impute?: boolean;
}
/**
 * A Bayesian causal forest (Hahn, Murray and Carvalho 2020; R: `bart_machine_bcf()`), y = mu(x, propensity) + b(x) treatment + noise, made by {@link bartMachineBcf},
 * {@link bartMachineLoad} or {@link fromBytes}
 */
export class BcfModel {
  private constructor();
  static fromBytes(bytes: Uint8Array): BcfModel;
  readonly kind: "bcf";
  readonly columns: readonly { readonly name: string; readonly levels: readonly string[] | null }[];
  readonly numSamples: number;
  /** Of mu */
  readonly numTrees: number;
  /** Of the effect b */
  readonly numEffectTrees: number;
  /** Whether the model has a model of the propensity score; else it was given the scores, and new rows need theirs */
  readonly estimatedPropensity: boolean;
  /** The average effects over the units, the treated and the others, as {@link CausalModel.estimates}; not of a loaded model */
  estimates(): { estimand: string[]; estimate: Float64Array; sd: Float64Array; lower: Float64Array; upper: Float64Array; n: Float64Array };
  /** R's `tidy()` of `bart_machine_causal(method = "bcf")`, as {@link CausalModel.tidy}; the level is by default that of the fit. Not of a loaded model. */
  tidy(options?: { confLevel?: number }): { term: string; estimate: number; "std.error": number; "conf.low": number; "conf.high": number; n: number }[];
  /** R's `augment()` of `bart_machine_causal(method = "bcf")`, as {@link CausalModel.augment} */
  augment(x: Data, treatment: ArrayLike<number>): Record<string, Label | null | undefined>[];
  /**
   * `num_units`, `num_treated` and `ate_draws`, the draws of the average effect over the training rows; not of a loaded model also
   * `averaged_ate_draws` (without the units that `excludeFlagged` leaves out), `att_draws`, `atc_draws`,
   * `estimates` (ATE, ATT, ATC x mean, sd, lower, upper), `num_averaged`, `num_flagged`
   */
  summaryValues(): Results;
  /** What only fitting gives, at the training rows (empty after loading), by the names of {@link CausalModel}'s */
  fitResults(): Results;
  /** The text that R prints, line for line */
  summary(): string;
  /**
   * R's `bcf_effects()`: the effects b(x) at the rows of x: `ate_draws`, the draws of their average, `cate_draws` (rows x draws), `cate_mean`, `cate_sd`,
   * `cate_lower`, `cate_upper`, `mu_0`, `mu_1`, `sd_0`, `sd_1`. propensity: the scores of the rows, if the model was given scores (and only then).
   */
  bcfEffects(x: Data, options?: PredictOptions & { confLevel?: number; propensity?: ArrayLike<number> }): Promise<Results>;
  toBytes(): Uint8Array;
  /** R's `bart_machine_save()`: writes `toBytes()` to a file (Node) */
  bartMachineSave(path: string): Promise<void>;
  free(): void;
}
/** A Bayesian causal forest. treatment: 0 or 1 per row (both must occur). x: missing values are imputed (see `impute`), and a
 * covariate of numbers called "propensity", as the column that the model adds, is called "x_propensity" in the trees, with a warning; new data keep the name. */
export function bartMachineBcf(x: Data, treatment: ArrayLike<number>, y: ArrayLike<number>, options: BcfFitOptions & { wait: false }): Promise<BartMachineBuild<BcfModel>>;
export function bartMachineBcf(x: Data, treatment: ArrayLike<number>, y: ArrayLike<number>, options?: BcfFitOptions): Promise<BcfModel>;

declare const api: {
  BartError: typeof BartError;
  Matrix: typeof Matrix;
  BartMachine: typeof BartMachine;
  engineVersion: typeof engineVersion;
  bartMachineBuildInfo: typeof bartMachineBuildInfo;
  setBartMachineGpu: typeof setBartMachineGpu;
  bartMachineGpuStatus: typeof bartMachineGpuStatus;
  bartMachineGpuDevices: typeof bartMachineGpuDevices;
  defaultOptions: typeof defaultOptions;
  bartMachine: typeof bartMachine;
  bartMachineLoad: typeof bartMachineLoad;
  fromBytes: typeof fromBytes;
  kFoldCv: typeof kFoldCv;
  bartMachineCV: typeof bartMachineCV;
  covImportanceTest: typeof covImportanceTest;
  varSelectionByPermute: typeof varSelectionByPermute;
  varSelectionByPermuteCv: typeof varSelectionByPermuteCv;
  Figure: typeof Figure;
  plots: typeof plots;
  investigateVarImportance: typeof investigateVarImportance;
  interactionInvestigator: typeof interactionInvestigator;
  rmseByNumTrees: typeof rmseByNumTrees;
  WrapperModel: typeof WrapperModel;
  CausalModel: typeof CausalModel;
  SurvivalModel: typeof SurvivalModel;
  RecurrentModel: typeof RecurrentModel;
  HurdleModel: typeof HurdleModel;
  CountModel: typeof CountModel;
  bartMachineCausal: typeof bartMachineCausal;
  bartMachineSurvival: typeof bartMachineSurvival;
  bartMachineCompetingRisks: typeof bartMachineCompetingRisks;
  bartMachineRecurrent: typeof bartMachineRecurrent;
  bartMachineHurdle: typeof bartMachineHurdle;
  bartMachineCount: typeof bartMachineCount;
  MulticlassModel: typeof MulticlassModel;
  bartMachineMulticlass: typeof bartMachineMulticlass;
  regressionErrors: typeof regressionErrors;
  predictBartMachineArr: typeof predictBartMachineArr;
  bartMachineArr: typeof bartMachineArr;
  classificationErrors: typeof classificationErrors;
  ConvergenceDiagnostics: typeof ConvergenceDiagnostics;
  olsResiduals: typeof olsResiduals;
  linearityTest: typeof linearityTest;
  dummifyData: typeof dummifyData;
  ExtendedModel: typeof ExtendedModel;
  bartMachineExtended: typeof bartMachineExtended;
  bartMachineOrdinal: typeof bartMachineOrdinal;
  BcfModel: typeof BcfModel;
  bartMachineBcf: typeof bartMachineBcf;
  BartMachineBuild: typeof BartMachineBuild;
};
export default api;
