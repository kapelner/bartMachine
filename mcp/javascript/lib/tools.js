// The tools, on the package bartmachine. Their names, arguments and answers are those of the R server (R/inst/mcp/bartmachine_mcp.R) and of the
// Python server (mcp/python/src/bartmachine_mcp/tools.py), whose structure this file follows; tools.json is a copy of the Python server's.
import { readFileSync, writeFileSync } from "node:fs";

import {
  byBytes, columnOf, historiesOf, isFile, isMissing, isText, newPredictors, numbersOf, numRows, predictorsOf, tableOf, text, ToolError, writeCsv,
} from "./data.js";
import bm from "./engine.js";
import { pngOf } from "./png.js";

export const DEFINITIONS = JSON.parse(readFileSync(new URL("./tools.json", import.meta.url), "utf8"));
export const engineVersion = bm.engineVersion;

const R_SERVER = 'the R server has it (Rscript -e "bartMachine::mcp_serve()")';
// The arguments that only the R server has
const R_ARGUMENTS = { load_model: { allow_rds: "reading RDS files" } };
const R_VALUES = { "save_model format rds": "the format rds" };

// What a Bayesian causal forest does not take (R's BCF_ARGUMENTS has the others)
const NOT_FOR_BCF = ["sparse", "sparse_covariates_only", "use_missing_data", "missing_indicators"];
// The names by which R's server takes a text column for true
const TRUE_TEXTS = ["TRUE", "true", "1", "yes"];
// The arguments that cross_validate takes for an ordinal model only
const ORDINAL_PARTS = ["ordinal_link", "linear_covariates", "random_intercepts"];
// The arguments of fit_model that make the sampler do more than the trees
const ADDITIONS = ["censored_column", "upper_column", "heteroskedastic", "variance_prior_sd", "nonparametric_errors", "error_prior", "linear_covariates", "random_intercepts"];

// The options of the fits: their names in the tools and in the package
const BART_OPTIONS = {
  num_trees: "numTrees", num_burn_in: "numBurnIn", num_samples: "numSamples", num_chains: "numChains", seed: "seed", k: "k", alpha: "alpha", beta: "beta", q: "q",
  nu: "nu", sparse: "sparse", use_missing_data: "useMissingData", missing_indicators: "missingIndicators",
};
// The quantities of the convergence diagnostics by the package's codes, under R's names; 3 is f(x) at a training row
const QUANTITIES = { 0: "sigsq", 1: "k", 2: "num_leaves", 5: "tau_sq" };
const MAX_DIAGNOSTICS = 20; // lines of the table in an answer, as in R's server
const MAGIC = "BARTMOD\n";
// Of a model of log(y) (response_transform log), whose predictions are on the scale of y and all else about log(y)
const NO_PREDICTION_INTERVALS = "intervals: a quantile model has no prediction intervals; for an interval that contains a new y with probability 0.9, fit two models, " +
  "with quantile 0.05 and 0.95, and take their predictions";
// The tools for the mean of y, which refuse a quantile model
const NOT_FOR_QUANTILES = ["variable_importance", "variable_selection", "importance_test", "error_assumptions", "check_assumption_homoskedasticity",
  "check_assumption_independence", "partial_dependence"];
// The errors of a quantile model: the mean check loss, the pseudo R^1 and the share of the responses at most their prediction
const QUANTILE_ERRORS = ["check_loss", "PseudoR1", "share_below"];
const unreliableMeans = (n) => `the predictions of ${n} rows are posterior means that a few extreme draws rule, so they can be far too large: use summarize_posterior_via median`;
const LOG_SCALE = "log(y): these numbers are about the model of log(y), so they do not compare with those of a model of y; predict and cross_validate are on the scale of y";
const ORDINAL_DEPENDENCE = "average_prediction is the average probability of the level; in latent it is the average latent mean, whose larger values mean higher levels";
const PLAIN = ["regression", "classification"];
const CALIBRATED_CLASSES = "bins has groups of rows with similar probabilities: observed is the share with the level, with its interval; calibration_error is the mean distance of " +
  "observed from predicted. location: is the level as frequent as predicted; spread: positive for probabilities too close to 0 and 1, negative for too cautious ones";
const CALIBRATED_INTERVALS = "coverage: the share of the responses in the central prediction interval of each level, with its interval. location: positive for responses above their " +
  "predictions; spread: positive for intervals that are too narrow, negative for too wide; omnibus: these and skewness together. coverage_by_prediction and the test " +
  "coverage: the share in the 90% intervals, in groups by the size of the prediction; a small p_value: they do not hold for small or for large predictions, " +
  "and heteroskedastic may help";
const DENSITIES = "log_density is a sum over the rows; compare it only between models of the same rows and response, with the same seed and k_folds. A difference within about 2 of its " +
  "difference_se of 0 decides nothing";
const SHOWN_LEVELS = [0.5, 0.8, 0.9, 0.95]; // of the coverage of the prediction intervals in an answer

/** The answer of a tool with its plot, as a PNG file */
export class Drawn {
  constructor(answer, png) {
    this.answer = answer;
    this.png = png;
  }
}
// The answer, and the figure if the call asks for it: not by default, since an image costs the client far more than the numbers
const withPlot = async (a, answer, figure, width = 800, height = 600) => (a.plot ? new Drawn(answer, pngOf((await figure()).pixels({ width, height }))) : answer);
// Figures one above the other, as one picture; heights: in pixels, by default all have the same share of the picture
const stackedAt = (figures, heights) => ({
  pixels({ width, height }) {
    const parts = figures.map((figure, i) => figure.pixels({ width, height: heights?.[i] ?? Math.floor(height / figures.length) }));
    const data = new Uint8ClampedArray(sum(parts.map((part) => part.data.length)));
    let at = 0;
    for (const part of parts) {
      data.set(part.data, at);
      at += part.data.length;
    }
    return { data, width, height: sum(parts.map((part) => part.height)) };
  },
});
const stacked = (...figures) => stackedAt(figures);
// The answer with the plots of a check of a model, of these heights, if the call asks for them. plot() gives a figure, or several by their names
const withPlots = (a, answer, check, ...heights) =>
  withPlot(a, answer, () => {
    const drawn = check.plot();
    return stackedAt(typeof drawn.pixels === "function" ? [drawn] : Object.values(drawn), heights);
  });
// Room for a name per predictor under the axis
function widthFor(f) {
  const trees = isExtended(f) ? f.model.trees() : f.model, { length } = trees.features;
  if (trees !== f.model) trees.free();
  return Math.min(1600, Math.max(800, 100 + 20 * length));
}

const TYPES = {
  string: (v) => typeof v === "string",
  boolean: (v) => typeof v === "boolean",
  integer: (v) => Number.isInteger(v),
  number: (v) => typeof v === "number",
  array: (v) => Array.isArray(v),
  object: (v) => v !== null && typeof v === "object" && !Array.isArray(v),
};

// The arguments that are given (null: not given), of the types that the definition asks for
function checked(tool, given) {
  if (!TYPES.object(given)) throw new ToolError("the arguments must be an object");
  const { properties, required = [] } = DEFINITIONS.find((d) => d.name === tool).inputSchema;
  const out = {};
  for (let [name, value] of Object.entries(given)) {
    if (value === null || value === undefined) continue;
    const onlyR = R_ARGUMENTS[tool]?.[name];
    if (onlyR !== undefined) {
      if (value === false) continue;
      throw new ToolError(`${name}: ${onlyR} is not available in this server; ${R_SERVER}`);
    }
    if (!Object.hasOwn(properties, name)) {
      throw new ToolError(`${tool} has no argument ${name}; it takes ${Object.keys(properties).join(", ") || "none"}`);
    }
    const wanted = properties[name];
    const value_ = typeof value === "string" ? R_VALUES[`${tool} ${name} ${value}`] : undefined;
    if (value_ !== undefined) throw new ToolError(`${name}: ${value_} is not available in this server; ${R_SERVER}`);
    const types = [wanted.type].flat();
    if (!types.some((t) => TYPES[t](value))) throw new ToolError(`${name} must be of type ${types.join(" or ")}`);
    const isArray = wanted.type === "array";
    if (isArray && wanted.items?.type === "string") value = value.map(text);
    const choices = wanted.enum ?? wanted.items?.enum;
    if (choices && (isArray ? value : [value]).some((v) => !choices.includes(v))) {
      throw new ToolError(`${name} must be ${isArray ? "among" : "one of"} ${choices.join(", ")}`);
    }
    out[name] = value;
  }
  const lacking = required.filter((name) => !Object.hasOwn(out, name));
  if (lacking.length) throw new ToolError(`${tool} needs ${lacking.join(", ")}`);
  return out;
}

// One chain unless asked for more, so that a seed gives the same model as in the other servers for any number of threads
function bartSettings(a) {
  const out = { seed: 1, numChains: 1 };
  for (const [name, option] of Object.entries(BART_OPTIONS)) if (a[name] !== undefined) out[option] = a[name];
  return out;
}

function confLevelOf(a, otherwise = 0.95) {
  const level = a.conf_level ?? otherwise;
  if (!(level > 0 && level < 1)) throw new ToolError("conf_level must be between 0 and 1");
  return level;
}

// ---- Small calculations

const range = (n) => Array.from({ length: n }, (_, i) => i);
const sum = (x) => x.reduce((a, b) => a + b, 0);
const mean = (x) => sum(x) / x.length;
const sd = (x) => {
  const m = mean(x);
  return x.length > 1 ? Math.sqrt(sum(x.map((v) => (v - m) ** 2)) / (x.length - 1)) : null;
};
// Of sorted numbers, as R's quantile() and NumPy's
function quantile(sorted, share) {
  const at = share * (sorted.length - 1), low = Math.floor(at);
  return low + 1 < sorted.length ? sorted[low] + (at - low) * (sorted[low + 1] - sorted[low]) : sorted[low];
}
const ascending = (x) => Float64Array.from(x).sort();
const largest = (row) => row.reduce((best, v, j) => (v > row[best] ? j : best), 0);

// Columns as an array of row objects
function tableRows(columns) {
  const names = Object.keys(columns);
  return range(columns[names[0]].length).map((i) => Object.fromEntries(names.map((name) => [name, columns[name][i]])));
}
const summaryRows = (r, prefix) =>
  tableRows({ estimate: r[`${prefix}_mean`], sd: r[`${prefix}_sd`], lower: r[`${prefix}_lower`], upper: r[`${prefix}_upper`] });
// The rows of an engine result of times x rows, in the columns from `first` on
const curves = (m, first, n) => range(n).map((i) => m.column(first + i));

/** The values of a response in order: numbers by value, texts by their bytes */
const classesOf = (y) => [...new Set(y)].sort((a, b) => (typeof a === "number" && typeof b === "number" ? a - b : byBytes(String(a), String(b))));

/** A fold per row, at random and balanced over the classes (the generator is mulberry32, as in the Python server) */
export function shuffledFolds(classes, numFolds, seed) {
  let state = seed | 0;
  const uniform = () => {
    state = (state + 0x6d2b79f5) | 0;
    let t = Math.imul(state ^ (state >>> 15), 1 | state);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
  const order = range(classes.length);
  for (let i = order.length - 1; i > 0; i--) {
    const j = Math.floor(uniform() * (i + 1));
    [order[i], order[j]] = [order[j], order[i]];
  }
  order.sort((i, j) => classes[i] - classes[j]);
  const folds = new Array(order.length);
  order.forEach((i, place) => (folds[i] = place % numFolds));
  return folds;
}

const confusionRows = (classes, counts) =>
  classes.map((c, i) => ({ actual: c, ...Object.fromEntries(classes.map((d, j) => [`predicted ${d}`, counts[i][j]])) }));

// p: the probabilities of the classes, an array per row
export function multiclassErrors(classes, codes, p) {
  const counts = classes.map(() => classes.map(() => 0));
  p.forEach((row, i) => counts[codes[i]][largest(row)]++);
  const ofActual = p.map((row, i) => row[codes[i]]);
  return {
    confusion_matrix: confusionRows(classes, counts),
    misclassification_error: 1 - sum(classes.map((_, c) => counts[c][c])) / codes.length,
    brier_score: mean(p.map((row) => sum(row.map((v) => v * v)))) - 2 * mean(ofActual) + 1,
    log_loss: -mean(ofActual.map(Math.log)),
  };
}

// A number that only the printed summary has
function printedNumber(printed, label) {
  const at = printed.indexOf(label);
  const found = at < 0 ? null : /^\s*([-+.\deE]+)/.exec(printed.slice(at + label.length));
  return found ? Number(found[1]) : undefined;
}

const without = (object, ...names) => Object.fromEntries(Object.entries(object).filter(([name]) => !names.includes(name)));
const defined = (object) => Object.fromEntries(Object.entries(object).filter(([, v]) => v !== undefined));
const take = (table, rows) => new Map([...table].map(([name, column]) => [name, rows.map((i) => column[i])]));
const namesOf = (model) => model.columns.map((c) => c.name);

// Whether the package has it as an ExtendedModel: one with additions to the sampler, or a model of log(y) or of a quantile
const isExtended = (f) => f.model instanceof bm.ExtendedModel;
// Whether the sampler does more than the trees: a linear part, random intercepts, censoring, heteroskedastic noise, nonparametric errors, an ordinal
// response
const hasAdditions = (f) => isExtended(f) &&
  (f.model.linearCovariates.length > 0 || f.model.randomIntercepts !== null || f.model.censored || f.model.heteroskedastic || f.model.nonparametricErrors
    || f.model.ordinal);
// The probability of a quantile model, else null
const quantileOf = (f) => (isExtended(f) ? f.model.quantile : null);
// The training response on the scale on which it is modelled
const modelledOf = (f) => (f.log ? Array.from(f.y, Math.log) : f.y);
// The answer, which says so if it is about log(y)
const withScale = (f, answer) => (f.log ? { ...answer, scale: LOG_SCALE } : answer);
// What to try when a check of the noise fails
const noiseAdvice = (f) => (f.log ? "fit_model heteroskedastic true, with response_transform log"
  : "fit_model heteroskedastic true or, for a positive right-skewed response, response_transform log");

// Whether the call asks for a model of log(y), after checking that the response can have one
function wantsLog(a, column, regression) {
  if ((a.response_transform ?? "none") === "none") return false;
  if (a.censored_column !== undefined || a.upper_column !== undefined) {
    throw new ToolError("response_transform log does not take censored_column or upper_column: give the logarithm of the response (and of the upper ends) instead");
  }
  if (!regression) throw new ToolError("response_transform: only for a regression");
  const notPositive = column.filter((v) => v <= 0).length;
  if (notPositive) {
    throw new ToolError(`response_transform log needs a response above 0, but ${notPositive} of the ${column.length} values are not; for a response with zeros use fit_hurdle`);
  }
  return true;
}
// The forest of the variance of the noise, if the call asks for it, with its prior
function noiseOf(a) {
  if (a.variance_prior_sd !== undefined && !a.heteroskedastic) throw new ToolError("variance_prior_sd needs heteroskedastic true");
  return a.heteroskedastic ? { heteroskedastic: true, ...(a.variance_prior_sd === undefined ? {} : { variancePriorSd: a.variance_prior_sd }) } : {};
}
// The option of a quantile model if the call asks for one, after checking that the other arguments and the response allow it
function wantsQuantile(a, regression) {
  if (a.quantile === undefined) return {};
  if (!(a.quantile > 0 && a.quantile < 1)) throw new ToolError("quantile must be a number strictly between 0 and 1");
  if (!regression) throw new ToolError("quantile: only for a regression");
  if (a.censored_column !== undefined || a.upper_column !== undefined) throw new ToolError("quantile does not take censored_column or upper_column");
  if (a.heteroskedastic) throw new ToolError("quantile does not take heteroskedastic: each quantile has trees of its own, so it needs no model of the variance");
  if (a.response_transform === "log") {
    throw new ToolError("quantile does not take response_transform log: give the logarithm of the response instead, and take exp() of the predictions and the credible intervals");
  }
  if (a.tune) throw new ToolError("quantile does not take tune: compare settings with cross_validate, which takes quantile and gives the check loss");
  return { quantile: a.quantile };
}
// What use gives of the trees as a plain model
async function withTrees(f, use) {
  if (!isExtended(f)) return use(f.model);
  const trees = f.model.trees();
  try {
    return await use(trees);
  } finally {
    trees.free();
  }
}
// The predictions of the training response, on the scale on which it is modelled
const fittedOf = async (f) => (f.log ? f.model.fitResults().in_sample_mean : isExtended(f) ? (await f.model.predict(f.X)).mean : f.model.predict(f.X));

/** The models that this process holds, under the ids that the fit tools return, and the tools that work on them */
export class Session {
  // id -> { model, kind, labels, probRule, X, y, settings, errors, multiclass, confLevel, log }. log: a model of log(y), whose y is as it was given. labels: of a classification, the class whose probability is
  // predicted, and the other. multiclass: the options of a multiclass model besides the settings. confLevel: of a Bayesian causal forest.
  // Models that were loaded have no X, y, settings and errors.
  #models = new Map();
  #count = 0;

  async call(name, given) {
    return this[name](checked(name, given));
  }

  // ---- Models

  #add(fitted) {
    const f = { labels: [], probRule: 0.5, settings: {}, errors: {}, multiclass: {}, ...fitted };
    const summary = this.#summary("", f); // first: a model whose summary fails is not kept
    const id = `m${++this.#count}`;
    this.#models.set(id, f);
    return { ...summary, model_id: id };
  }

  #get(a, tool = "", kinds = null) {
    const f = this.#models.get(a.model_id);
    if (!f) throw new ToolError(`unknown model_id "${a.model_id}"; list_models shows the models of this session`);
    if (kinds && !kinds.includes(f.kind)) throw new ToolError(`${tool} works on ${kinds.join(" or ")} models; this one is ${f.kind}`);
    return f;
  }

  #getWithData(a, tool, kinds) {
    const f = this.#get(a, tool, kinds);
    if (quantileOf(f) !== null && NOT_FOR_QUANTILES.includes(tool)) {
      throw new ToolError(`${tool} does not take quantile models; this one is of the ${text(quantileOf(f))} quantile`);
    }
    if (!f.X) throw new ToolError(`${tool} needs the training data, which a loaded model does not have: fit the model again`);
    return f;
  }

  // A model that its data and settings give again, for the tools that fit more of them
  #getPlain(a, tool, kinds) {
    const f = this.#getWithData(a, tool, kinds);
    if (hasAdditions(f) && f.kind !== "ordinal") throw new ToolError(`${tool} does not take models with linear_covariates, random_intercepts, censoring, heteroskedastic noise or nonparametric_errors`);
    return f;
  }

  // The settings for the functions that fit more models of the same data with numbers of trees of their own
  #withoutTrees(f) {
    return without(f.settings, "numTrees");
  }

  // How the functions of the package shall take the response, and for an ordinal model its parts
  #response(f) {
    if (f.kind === "ordinal") return f.ordinal;
    return f.kind === "classification" ? { classification: true, positiveClass: f.labels[0] } : { classification: false };
  }

  #summary(id, f) {
    const m = f.model;
    if ([...PLAIN, "multiclass", "ordinal"].includes(f.kind)) {
      const names = namesOf(m), trees = isExtended(f) ? m.trees() : m;
      const s = {
        model_id: id, kind: f.kind, task: f.kind, n: f.X && numRows(f.X), num_predictors: names.length, predictors: names, num_trees: trees.numTrees,
        num_burn_in: f.X && (f.settings.numBurnIn ?? 250), num_samples: m.numSamples, num_chains: f.settings.numChains,
      };
      if (f.kind === "regression") {
        if (f.log) Object.assign(s, { response_transform: "log", scale: LOG_SCALE });
        const noise = () => { // of a heteroskedastic model, whose sigma is a constant; a loaded one does not know the noise of its training rows
          const { noise_sd_min, noise_sd_median, noise_sd_max } = m.summaryValues();
          return Number.isNaN(noise_sd_min) ? {} : { noise_sd_min, noise_sd_median, noise_sd_max };
        };
        Object.assign(s, quantileOf(f) === null
          ? { training_rmse: f.errors.rmse, training_pseudo_r2: f.errors.PseudoRsq, ...(isExtended(f) && m.heteroskedastic ? noise() : { sigma_estimate: Math.sqrt(mean(trees.getSigsqs())) }) }
          : { // no sigma: that of the model is not the noise's
            quantile: quantileOf(f), k: m.summaryValues().prior_k, training_check_loss: f.errors.check_loss, training_pseudo_r1: f.errors.PseudoR1,
            training_share_below: f.errors.share_below,
          });
        if (isExtended(f) && m.censored) s.censored = true;
        if (isExtended(f) && m.nonparametricErrors) Object.assign(s, { nonparametric_errors: true, mean_num_clusters: m.summaryValues().num_clusters_mean });
      } else {
        Object.assign(s, f.kind === "multiclass" ? { classes: m.classes.map(text), multiclass_method: m.method }
          : f.kind === "ordinal" ? { classes: m.classes } : { target_level: f.labels[0] });
        s.training_misclassification = f.errors.misclassification_error;
      }
      if (trees !== m) trees.free();
      return defined(s);
    }
    const numbers = m.summaryValues();
    const one = (name) => numbers[name][0];
    const s = { model_id: id, kind: f.kind, num_samples: m.numSamples };
    if (m instanceof bm.BcfModel) {
      if (f.kind === "causal") {
        return { ...s, method: "bcf", estimates: tableRows(m.estimates()), num_flagged: one("num_flagged"), conf_level: f.confLevel, covariates: namesOf(m) };
      }
      const draws = ascending(numbers.ate_draws.data ?? numbers.ate_draws);
      return {
        ...s, ate: mean(numbers.ate_draws.data ?? numbers.ate_draws), ate_lower: quantile(draws, 0.025), ate_upper: quantile(draws, 0.975), num_trees: m.numTrees,
        num_effect_trees: m.numEffectTrees, covariates: namesOf(m),
      };
    }
    if (f.kind === "causal") Object.assign(s, { method: "s_learner", estimates: tableRows(m.estimates()), num_flagged: one("num_flagged") });
    else if (f.kind === "hurdle") Object.assign(s, { n: one("num_rows"), num_zeros: one("num_zeros"), log_transform: one("log_transform") !== 0 });
    else if (f.kind === "count") {
      Object.assign(s, { n: one("num_rows"), family: m.family, base_rate: one("base_rate"), prior_sd: one("prior_sd") });
      if (m.family === "negative_binomial") {
        Object.assign(s, { dispersion: one("dispersion_mean"), dispersion_lower: one("dispersion_lower"), dispersion_upper: one("dispersion_upper") });
      }
    }
    else {
      const counts = { subjects: one("num_subjects"), records: one("num_records") };
      if (f.kind === "recurrent") counts.events = one("num_events");
      else {
        const events = Array.from(numbers.event_counts);
        Object.assign(counts, { censored: one("num_censored"), events: f.kind === "competing_risks" ? events : events[0] });
      }
      const times = m.times;
      Object.assign(s, { counts, num_grid_times: times.length, first_time: times[0], last_time: times.at(-1), num_event_types: m.roles.length });
    }
    return { ...s, conf_level: m.confLevel, covariates: namesOf(m) };
  }

  // ---- Fits

  #frame(a) {
    return tableOf(a.data, a.data_csv_path);
  }

  // Whether a response is one of classes: text, boolean, or only the values 0 and 1
  #labelled(column) {
    return isText(column) || column.every((v) => v === 0 || v === 1);
  }

  #complete(column) {
    if (column.some((v) => isMissing(v) || v === "")) throw new ToolError("the response has missing values: drop those rows first");
  }

  #classes(column) {
    const classes = classesOf(column);
    if (classes.length < 2) throw new ToolError("classification needs a response with at least two values; this one has 1");
    return classes;
  }

  // The class whose probability is predicted, as in R: "1" of 0 and 1, else the first; and the other
  #labels(classes) {
    const labels = classes.map(text);
    return labels[0] === "0" && labels[1] === "1" ? ["1", "0"] : labels;
  }

  async fit_model(a) {
    const table = this.#frame(a);
    const column = columnOf(table, a.response, "response");
    const X = predictorsOf(table, a.predictors, [a.response, a.censored_column, a.upper_column]);
    const task = a.task ?? "auto";
    this.#complete(column);
    const settings = bartSettings(a);
    if (a.tune) {
      const fixed = ["k", "nu", "q"].filter((name) => a[name] !== undefined);
      if (fixed.length) throw new ToolError(`tune chooses ${fixed.join(", ")}: leave it out, or fit without tune`);
    } else if (a.k_folds !== undefined) throw new ToolError("k_folds is for tune: set tune to true, or use cross_validate");
    const ofClasses = ["multiclass_method", "class_order", "reference_class"].filter((name) => a[name] !== undefined);
    const notMulticlass = () => {
      if (ofClasses.length) throw new ToolError(`${ofClasses.join(", ")}: only for a response of more than two classes`);
    };
    const parts = this.#parts(a, table, X), partsGiven = ADDITIONS.filter((name) => a[name] !== undefined).join(", "), hasParts = Object.keys(parts).length > 0;
    if (a.ordered_levels !== undefined) {
      wantsQuantile(a, false);
      wantsLog(a, column, false);
      notMulticlass();
      if (a.prob_rule_class !== undefined) throw new ToolError("prob_rule_class is for a response of two classes");
      return this.#add(await this.#fitOrdinal(X, column, parts, settings, a));
    }
    if (a.ordinal_link !== undefined) throw new ToolError("ordinal_link is for an ordinal model: give ordered_levels, the levels of the response from lowest to highest");
    const notForTune = ADDITIONS.filter((name) => a[name] !== undefined && !["heteroskedastic", "variance_prior_sd"].includes(name)).join(", ");
    if (Object.keys(parts).some((name) => !["heteroskedastic", "variancePriorSd"].includes(name)) && a.tune && a.quantile === undefined) {
      throw new ToolError(`tune does not take models with ${notForTune}: fit without tune`);
    }
    const probRule = a.prob_rule_class ?? 0.5;
    if (task === "regression" || (task === "auto" && !this.#labelled(column))) {
      if (isText(column)) throw new ToolError(`regression needs a numeric response; "${a.response}" is not`);
      notMulticlass();
      if (a.prob_rule_class !== undefined) throw new ToolError("prob_rule_class is for a response of two classes");
      const quantile = wantsQuantile(a, true);
      return this.#add(await this.#fitPlain({ kind: "regression", labels: [], probRule, X, y: column, settings, log: wantsLog(a, column, true) }, a, { ...parts, ...quantile }));
    }
    wantsQuantile(a, false);
    wantsLog(a, column, false);
    const onlyRegression = ["censored_column", "upper_column", "heteroskedastic", "nonparametric_errors", "error_prior"].filter((name) => a[name]);
    if (onlyRegression.length) throw new ToolError(`${onlyRegression.join(", ")}: only for a regression`);
    const classes = this.#classes(column);
    if (hasParts && classes.length > 2) {
      throw new ToolError(`${partsGiven}: not for a response of more than two classes, unless ordered_levels makes the model ordinal`);
    }
    if (classes.length === 2) {
      notMulticlass();
      return this.#add(await this.#fitPlain({ kind: "classification", labels: this.#labels(classes), probRule, X, y: column.map(text), settings }, a, parts));
    }
    if (a.prob_rule_class !== undefined) throw new ToolError("prob_rule_class is for a response of two classes");
    const byText = new Map(classes.map((c) => [text(c), c]));
    for (const name of ["class_order", "reference_class"]) {
      const unknown = [a[name] ?? []].flat().filter((c) => !byText.has(c));
      if (unknown.length) throw new ToolError(`${name}: the response has no class ${unknown.join(", ")}; its classes are ${[...byText.keys()].join(", ")}`);
    }
    const multiclass = defined({
      multiclassMethod: a.multiclass_method, classOrder: a.class_order?.map((c) => byText.get(c)), referenceClass: a.reference_class && byText.get(a.reference_class),
    });
    if (a.tune) Object.assign(settings, await this.#tuneMulticlass(X, column, classes, { ...settings, ...multiclass }, a.k_folds ?? 5));
    const model = await bm.bartMachineMulticlass(X, column, { ...settings, ...multiclass });
    const errors = { misclassification_error: this.#firstOf(model.fitResults().misclassified) };
    return this.#add({ model, kind: "multiclass", X, y: column, settings, errors, multiclass });
  }

  // The additions to the sampler that the call asks for, as the package takes them
  #parts(a, table, X) {
    const out = {};
    if (a.censored_column !== undefined && a.upper_column !== undefined) throw new ToolError("give censored_column or upper_column, not both");
    if (a.censored_column !== undefined) out.censored = this.#censored(table, a.censored_column);
    if (a.upper_column !== undefined) out.yUpper = numbersOf(table, a.upper_column, "upper_column");
    Object.assign(out, noiseOf(a));
    if (a.nonparametric_errors) out.nonparametricErrors = true;
    if (a.error_prior) out.errorPrior = Object.fromEntries(Object.entries(a.error_prior).map(([name, v]) => [name.replace(/_[a-z]/g, (c) => c[1].toUpperCase()), v]));
    const linear = a.linear_covariates ?? [], group = a.random_intercepts;
    for (const [argument, names] of [["linear_covariates", linear], ["random_intercepts", group === undefined ? [] : [group]]]) {
      const unknown = names.filter((name) => !X.has(name));
      if (unknown.length) throw new ToolError(`${argument}: no predictor ${unknown.join(", ")}; the predictors are ${[...X.keys()].join(", ")}`);
    }
    if (linear.length) out.linearCovariates = linear;
    if (group !== undefined) {
      out.randomIntercepts = group;
      X.set(group, X.get(group).map((v) => (isMissing(v) ? null : text(v)))); // numbers are labels of groups here
    }
    return out;
  }

  async #fitOrdinal(X, column, parts, settings, a) {
    for (const name of ["censored_column", "upper_column", "heteroskedastic", "nonparametric_errors", "error_prior"]) if (a[name]) throw new ToolError(`${name}: only for a regression`);
    const { y, ordinal } = this.#ordered(column, a, parts);
    let model;
    if (a.tune) { // R's bartMachineCV: the setting with the smallest out-of-fold ranked probability score
      const { numTrees, ...others } = settings, kFolds = a.k_folds ?? 5;
      this.#checkFolds(kFolds, y.length);
      const cv = await bm.bartMachineCV(X, y, { kFolds, ...defined({ numTreesCvs: numTrees && [numTrees] }), ...ordinal, ...others });
      model = cv.model;
      settings.numTrees = cv.cvStats.num_trees[0];
      if (a.ordinal_link !== "cloglog") settings.k = cv.cvStats.k[0]; // which has no k
    } else model = await bm.bartMachineOrdinal(X, y, ordinal.levels, { ...without(ordinal, "levels"), ...settings });
    return { model, kind: "ordinal", X, y, settings, ordinal, errors: { misclassification_error: this.#firstOf(model.fitResults().misclassification_error) } };
  }

  // The response of an ordinal model as texts, and its levels, link and parts as the package takes them
  #ordered(column, a, parts) {
    const levels = a.ordered_levels;
    if (levels.length < 3 || new Set(levels).size < levels.length) {
      throw new ToolError("ordered_levels must be three or more different levels; a response of two is a classification without it");
    }
    const y = column.map(text), unlisted = [...new Set(y)].filter((v) => !levels.includes(v));
    if (unlisted.length) throw new ToolError(`ordered_levels: the response has values not listed: ${unlisted.join(", ")}`);
    return { y, ordinal: { levels, ...defined({ ordinalLink: a.ordinal_link }), ...parts } };
  }

  #firstOf(result) {
    return (result.data ?? result)[0];
  }

  async #fitPlain(f, a, parts) {
    if (a.tune) Object.assign(f.settings, await this.#tune(f, a.k_folds ?? 5, noiseOf(a)));
    const options = { ...this.#response(f), ...f.settings };
    f.yUpper = parts.censored ? parts.censored.map((c, i) => (c ? Infinity : f.y[i])) : parts.yUpper; // of a censored regression
    if (f.log || Object.keys(parts).length) {
      const more = { ...(f.log ? { responseTransform: "log" } : {}), ...(f.kind === "classification" ? { probRuleClass: f.probRule } : {}) };
      f.model = await bm.bartMachineExtended(f.X, f.y, { ...options, ...parts, ...more });
    } else f.model = await bm.bartMachine(f.X, f.y, options);
    if (quantileOf(f) === null) f.errors = this.#errors(f, modelledOf(f), await fittedOf(f));
    else {
      const found = f.model.fitResults();
      f.errors = Object.fromEntries(QUANTILE_ERRORS.map((name) => [name, this.#firstOf(found[name])]));
    }
    return f;
  }

  // Of predictions of the training response y, on the same scale
  #errors(f, y, prediction) {
    if (f.kind === "regression") return bm.regressionErrors(y, prediction);
    const { counts, misclassification_error, brier_score, log_loss } = bm.classificationErrors(y.map((v) => v === f.labels[0]), prediction, { probRuleClass: f.probRule });
    return { confusion_matrix: confusionRows(f.labels, counts), misclassification_error, brier_score, log_loss };
  }

  // R's bartMachineCV: the grid point with the smallest out-of-fold RMSE (of log(y) for a model of it, as in R) or Brier score. nu and q have
  // no effect on a heteroskedastic model (noise)
  async #tune(f, kFolds, noise) {
    this.#checkFolds(kFolds, f.y.length);
    const trees = f.settings.numTrees === undefined ? [50, 200] : [f.settings.numTrees];
    const grid = f.kind === "regression"
      ? [2, 3, 5].flatMap((k) => (noise.heteroskedastic ? [[3, 0.9]] : [[3, 0.9], [3, 0.99], [10, 0.75]]).flatMap(([nu, q]) => trees.map((numTrees) => ({ numTrees, nu, q, k }))))
      : trees.map((numTrees) => ({ numTrees })); // the sampler finds k itself (sampleK, the default for classification)
    const y = modelledOf(f);
    const { predictions } = await bm.kFoldCv(f.X, y, grid, { kFolds, ...this.#response(f), ...this.#withoutTrees(f), ...noise });
    const loss = f.kind === "regression" ? "rmse" : "brier_score";
    const losses = grid.map((_, j) => this.#errors(f, y, predictions.column(j))[loss]);
    return grid[losses.indexOf(Math.min(...losses))];
  }

  // The errors of a multiclass model in k-fold cross-validation
  async #outOfFold(X, y, classes, settings, kFolds) {
    const codes = y.map((v) => classes.indexOf(v));
    if (classes.some((_, c) => codes.filter((v) => v === c).length < 2)) throw new ToolError("cross-validation needs at least two rows of every class");
    const folds = shuffledFolds(codes, kFolds, settings.seed);
    const p = new Array(y.length);
    for (const fold of range(kFolds)) {
      const out = range(y.length).filter((i) => folds[i] === fold), into = range(y.length).filter((i) => folds[i] !== fold);
      if (out.length === 0) continue;
      const model = await bm.bartMachineMulticlass(take(X, into), into.map((i) => y[i]), settings);
      const predicted = await model.predict(newPredictors(model.columns, take(X, out)).X);
      out.forEach((i, place) => (p[i] = predicted.row(place)));
      model.free();
    }
    return multiclassErrors(classes.map(text), codes, p);
  }

  async #tuneMulticlass(X, y, classes, settings, kFolds) {
    this.#checkFolds(kFolds, y.length);
    let best = null, smallest = Infinity;
    for (const numTrees of settings.numTrees === undefined ? [50, 200] : [settings.numTrees]) {
      const { brier_score } = await this.#outOfFold(X, y, classes, { ...settings, numTrees }, kFolds);
      if (brier_score < smallest) [best, smallest] = [{ numTrees }, brier_score];
    }
    return best;
  }

  #checkFolds(kFolds, n) {
    if (!(kFolds >= 2 && kFolds <= n)) throw new ToolError("k_folds must be at least 2 and at most the number of rows");
  }

  async fit_causal(a) {
    const table = this.#frame(a);
    const column = columnOf(table, a.response, "response"), treated = columnOf(table, a.treatment, "treatment");
    const X = predictorsOf(table, a.predictors, [a.response, a.treatment]);
    if (column.some(isMissing) || treated.some(isMissing)) {
      throw new ToolError("the response and the treatment must have no missing values: drop those rows first");
    }
    const groups = classesOf(treated);
    if (groups.length !== 2) throw new ToolError(`treatment: the column must have two values, for control and treated; it has ${groups.length}`);
    const isTreated = treated.map((v) => Number(v === groups[1]));
    if (a.method === "bcf") return this.#fitBcf(a, X, isTreated, column);
    const given = defined({ propensity: a.propensity, excludeFlagged: a.exclude_flagged, sparseCovariatesOnly: a.sparse_covariates_only });
    let y = column;
    if (isText(column)) {
      const levels = classesOf(column);
      if (levels.length !== 2) throw new ToolError(`response: the outcome must be numeric or have two values; it has ${levels.length}`);
      const event = a.event_level ?? levels[1];
      if (!levels.includes(event)) throw new ToolError(`event_level must be one of ${levels.join(", ")}`);
      Object.assign(given, { binary: true, eventLevel: event });
      y = column.map((v) => Number(v === event));
    } else if (a.event_level !== undefined) throw new ToolError("event_level is only for a text or boolean response");
    const model = await bm.bartMachineCausal(X, isTreated, y, { confLevel: confLevelOf(a), ...given, ...bartSettings(a) });
    return this.#add({ model, kind: "causal", X });
  }

  async #fitBcf(a, X, treated, y) {
    if (isText(y) || a.event_level !== undefined) throw new ToolError("method bcf fits a numeric response; use method s_learner for a binary one");
    if (a.propensity === false) throw new ToolError("method bcf needs the propensity score, which it estimates: leave propensity out");
    const others = NOT_FOR_BCF.filter((name) => a[name] !== undefined);
    if (others.length) throw new ToolError(`method bcf does not take ${others.join(", ")}`);
    const confLevel = confLevelOf(a);
    const model = await bm.bartMachineBcf(X, treated, y, { confLevel, ...defined({ excludeFlagged: a.exclude_flagged }), ...bartSettings(a) });
    return this.#add({ model, kind: "causal", X, confLevel });
  }

  #grid(a) {
    return { ...defined({ numTimePoints: a.num_time_points }), confLevel: confLevelOf(a), ...bartSettings(a) };
  }

  async fit_survival(a) {
    const table = this.#frame(a);
    const time = numbersOf(table, a.time, "time");
    const event = columnOf(table, a.event, "event").map((v) => ({ TRUE: 1, FALSE: 0 })[v] ?? v);
    if (!event.every((v) => Number.isInteger(v) && v >= 0)) {
      throw new ToolError("event: the column must have whole numbers without missing values: 0 for censored, 1, ..., C for the type of event");
    }
    const X = predictorsOf(table, a.predictors, [a.time, a.event]);
    const competing = event.some((v) => v > 1);
    const model = await (competing ? bm.bartMachineCompetingRisks : bm.bartMachineSurvival)(X, time, event, this.#grid(a));
    return this.#add({ model, kind: competing ? "competing_risks" : "survival", X });
  }

  async fit_recurrent(a) {
    const table = this.#frame(a);
    const end = numbersOf(table, a.end_time, "end_time");
    const histories = historiesOf(a, table);
    const X = predictorsOf(table, a.predictors, [a.end_time, a.event_times_column]);
    return this.#add({ model: await bm.bartMachineRecurrent(X, histories, end, this.#grid(a)), kind: "recurrent" });
  }

  async fit_hurdle(a) {
    const table = this.#frame(a);
    const y = numbersOf(table, a.response, "response");
    const X = predictorsOf(table, a.predictors, [a.response]);
    const model = await bm.bartMachineHurdle(X, y, { confLevel: confLevelOf(a), ...defined({ logTransform: a.log_transform }), ...bartSettings(a) });
    return this.#add({ model, kind: "hurdle", X, y });
  }

  async fit_count(a) {
    const table = this.#frame(a);
    const y = numbersOf(table, a.response, "response");
    const X = predictorsOf(table, a.predictors, [a.response, a.exposure_column]);
    const exposure = a.exposure_column === undefined ? undefined : numbersOf(table, a.exposure_column, "exposure_column");
    const given = defined({ family: a.family, exposure, priorSd: a.prior_sd, dispersionPrior: a.dispersion_prior });
    return this.#add({ model: await bm.bartMachineCount(X, y, { confLevel: confLevelOf(a), ...given, ...bartSettings(a) }), kind: "count", X, y });
  }

  // ---- Predictions

  async predict(a) {
    const f = this.#get(a), m = f.model;
    const table = this.#frame(a);
    const { X, warnings } = newPredictors(m.columns, table);
    const extra = warnings.length ? { warnings } : {};
    const kindsOf = {
      intervals: ["regression"], summarize_posterior_via: ["regression"], type: ["classification", "multiclass", "ordinal"], propensity_column: ["causal", "bcf"],
      rmst_horizon: ["survival", "competing_risks", ...(a.times === undefined ? [] : ["regression"])],
      end_time: ["recurrent"], event_times: ["recurrent"], event_times_column: ["recurrent"], exposure_column: ["count"],
    };
    for (const [name, kinds] of Object.entries(kindsOf)) {
      if (a[name] !== undefined && !kinds.includes(f.kind) && !["none", "mean"].includes(a[name])) {
        throw new ToolError(`${name} is for ${kinds.join(" or ")} models; this one is ${f.kind}`);
      }
    }
    const confLevel = confLevelOf(a), asClass = a.type === "class";
    const extended = isExtended(f);
    if (a.times !== undefined) {
      if (!(extended && m.censored)) throw new ToolError("times: only a censored regression model (fit_model with censored_column) gives survival curves");
      if ((a.intervals ?? "none") !== "none") throw new ToolError("intervals: the survival curves have their own; leave it out with times");
      const r = await m.bartMachineAftSurvival(X, a.times, defined({ logScale: a.log_scale, rmstHorizon: a.rmst_horizon, confLevel }));
      return this.#curves(f, a, X, extra, r, "survival curves of an accelerated failure time model");
    }
    if (a.log_scale !== undefined) throw new ToolError("log_scale is for the survival curves of a censored regression: give times too");
    let rows, note;
    const via = a.summarize_posterior_via ?? "mean";
    const all = extended ? await m.predict(X, { confLevel, summarizePosteriorVia: via }) : null; // of an extended model everything at once
    if (all?.unreliable_means?.[0] > 0) extra.warnings = [...warnings, unreliableMeans(all.unreliable_means[0])];
    if (f.kind === "regression") {
      const columns = { prediction: extended ? all.y_hat : await m.predict(X, { summarizePosteriorVia: via }) };
      const intervals = a.intervals ?? "none";
      if (intervals === "prediction" && quantileOf(f) !== null) throw new ToolError(NO_PREDICTION_INTERVALS);
      if (intervals !== "none") {
        const credible = intervals === "credible", prefix = credible ? "ci" : "pi", of = credible ? "" : "prediction_";
        const ends = extended ? null : await (credible ? m.calcCredibleIntervals(X, { confLevel }) : m.calcPredictionIntervals(X, { confLevel }));
        Object.assign(columns, {
          [`${prefix}_lower`]: extended ? all[`${of}lower`] : ends.column(0), [`${prefix}_upper`]: extended ? all[`${of}upper`] : ends.column(1),
        });
      }
      [rows, note] = [tableRows(columns), f.log ? `posterior ${via} of E(y | x), on the scale of y (the model is one of log(y))`
        : quantileOf(f) === null ? `posterior ${via} of f(x)` : `posterior ${via} of the ${text(quantileOf(f))} quantile of y given x`];
    } else if (f.kind === "classification") {
      const p = Array.from(extended ? all.mean : await m.predict(X));
      [rows, note] = asClass
        ? [p.map((v) => ({ prediction: f.labels[v > f.probRule ? 0 : 1] })), "predicted class"]
        : [p.map((v) => ({ prediction: v })), `probability of "${f.labels[0]}"`];
    } else if (["multiclass", "ordinal"].includes(f.kind)) {
      const p = (extended ? all.class_probs : await m.predict(X)).toArrays(), classes = m.classes.map(text);
      [rows, note] = asClass
        ? [p.map((row) => ({ prediction: classes[largest(row)] })), "predicted class (the most probable)"]
        : [p.map((row) => Object.fromEntries(classes.map((c, j) => [c, row[j]]))), "probability of each class (one column per class)"];
    } else if (f.kind === "causal") {
      const propensity = a.propensity_column === undefined ? undefined : numbersOf(table, a.propensity_column, "propensity_column");
      const r = await (m instanceof bm.BcfModel ? m.bcfEffects(X, defined({ propensity, confLevel })) : m.predict(X, defined({ newPropensity: propensity, confLevel })));
      rows = summaryRows(r, "cate").map((row, i) => ({ ...row, mu_0: r.mu_0[i], mu_1: r.mu_1[i] }));
      note = "conditional average treatment effect at each row (estimate, sd, interval), and the predicted outcome without (mu_0) and with (mu_1) treatment";
    } else if (f.kind === "bcf") {
      const propensity = a.propensity_column === undefined ? undefined : numbersOf(table, a.propensity_column, "propensity_column");
      const r = await m.bcfEffects(X, defined({ propensity, confLevel }));
      rows = tableRows({ cate: r.cate_mean, lower: r.cate_lower, upper: r.cate_upper });
      extra.ate = mean(r.ate_draws.data ?? r.ate_draws);
      note = "treatment effect b(x) at each row with its credible interval; ate is their mean";
    } else if (f.kind === "recurrent") {
      if (a.end_time === undefined) throw new ToolError("end_time: recurrent-event predictions need the column of the new rows' end of follow-up");
      const r = await m.predict(X, historiesOf(a, table), numbersOf(table, a.end_time, "end_time"), { confLevel });
      const times = m.times;
      rows = summaryRows(r, "expected");
      extra.records = tableRows({
        subject: r.record_subject.map((v) => v + 1), time: r.record_time.map((v) => times[v]), num_previous: r.record_num_previous,
        time_since: r.record_time_since, y: r.record_y, intensity: r.intensity_mean, intensity_lower: r.intensity_lower, intensity_upper: r.intensity_upper,
        cumulative: r.cumulative_mean, cumulative_lower: r.cumulative_lower, cumulative_upper: r.cumulative_upper,
      });
      note = "expected number of events of each row by its end time; records holds the intensity and cumulative events at each grid time";
    } else if (f.kind === "hurdle") {
      const r = await m.predict(X, { confLevel });
      rows = tableRows({
        y_hat: r.mean, ci_lower: r.lower, ci_upper: r.upper, pi_lower: r.pi_lower, pi_upper: r.pi_upper, prob_zero: r.prob_zero, positive_mean: r.positive_mean,
      });
      note = "y_hat = E(y | x) with credible (ci_) and prediction (pi_) intervals, prob_zero = P(y = 0 | x), positive_mean = E(y | x, y > 0)";
    } else if (f.kind === "count") {
      const exposure = a.exposure_column === undefined ? undefined : numbersOf(table, a.exposure_column, "exposure_column");
      const r = await m.predict(X, defined({ exposure, confLevel }));
      rows = tableRows({ y_hat: r.mean, ci_lower: r.lower, ci_upper: r.upper, pi_lower: r.pi_lower, pi_upper: r.pi_upper, prob_zero: r.prob_zero });
      note = `y_hat = expected count${exposure === undefined ? " for an exposure of 1" : ""} with credible (ci_) and prediction (pi_, of a new count) intervals, prob_zero = P(y = 0 | x)`;
    } else {
      const r = await m.predict(X, defined({ rmstHorizon: a.rmst_horizon, confLevel }));
      return this.#curves(f, a, X, extra, r, "survival curves: survival[row][time] at the grid times, each value up to the next one; also median survival (null: the curve stays above 1/2) and RMST per row, and average_survival and average_rmst over the rows");
    }
    if (a.output_csv_path !== undefined) {
      writeCsv(a.output_csv_path, rows);
      return { rows: rows.length, columns: Object.keys(rows[0]), written_to: a.output_csv_path, prediction_is: note, ...without(extra, "records") };
    }
    return { prediction_is: note, predictions: rows, ...extra };
  }

  // Predictions of survival, competing risks and censored regressions
  #curves(f, a, X, extra, r, note) {
    const times = r.times, n = numRows(X), causes = f.kind === "competing_risks" ? range(f.model.numEvents) : [];
    const parts = { "": "mean", _lower: "lower", _upper: "upper" };
    const out = {
      prediction_is: note,
      times,
      survival: curves(r.survival_mean, 0, n), survival_lower: curves(r.survival_lower, 0, n), survival_upper: curves(r.survival_upper, 0, n),
      average_survival: tableRows({ time: times, estimate: r.average_survival_mean, lower: r.average_survival_lower, upper: r.average_survival_upper }),
    };
    if (causes.length) {
      for (const [suffix, part] of Object.entries(parts)) { // times x (rows of cause 1, rows of cause 2, ...)
        out[`incidence${suffix}`] = Object.fromEntries(causes.map((c) => [`cause_${c + 1}`, curves(r[`incidence_${part}`], c * n, n)]));
      }
      out.average_incidence = causes.flatMap((c) =>
        tableRows({
          time: times, estimate: r.average_incidence_mean.column(c), lower: r.average_incidence_lower.column(c), upper: r.average_incidence_upper.column(c),
        }).map((row) => ({ event: c + 1, ...row })));
    }
    out.median_survival = tableRows({ estimate: r.median_estimate, lower: r.median_lower, upper: r.median_upper });
    Object.assign(out, { rmst: summaryRows(r, "rmst"), average_rmst: summaryRows(r, "average_rmst"), rmst_horizon: r.rmst_horizon[0] });
    if (a.output_csv_path !== undefined) { // the main table: a line per row and time
      const rows = range(n).flatMap((i) => Array.from(times, (time, j) => ({
        row: i + 1, time, survival: r.survival_mean.get(j, i), survival_lower: r.survival_lower.get(j, i), survival_upper: r.survival_upper.get(j, i),
        ...Object.fromEntries(causes.map((c) => [`incidence_cause_${c + 1}`, r.incidence_mean.get(j, c * n + i)])),
      })));
      writeCsv(a.output_csv_path, rows);
      const { average_survival, average_incidence, median_survival, rmst, average_rmst, rmst_horizon } = out;
      return {
        rows: rows.length, columns: Object.keys(rows[0]), written_to: a.output_csv_path,
        prediction_is: isExtended(f) ? "survival curves, a line per row and time" : "survival curves, a line per row and grid time",
        average_survival, ...(average_incidence && { average_incidence }), median_survival, rmst, average_rmst, rmst_horizon, ...extra,
      };
    }
    return { ...out, ...extra };
  }

  async hazard_ratio(a) {
    const f = this.#get(a, "hazard_ratio", ["survival", "competing_risks"]);
    const [one, zero] = ["data_1", "data_0"].map((name) => newPredictors(f.model.columns, tableOf(a[name], a[`${name}_csv_path`], name)));
    const event = a.event ?? 1;
    if (!(event >= 1 && event <= f.model.numEvents)) throw new ToolError(`event must be a type of event of the model: 1 to ${f.model.numEvents}`);
    const r = await f.model.bartMachineHazardRatio(one.X, zero.X, { event, confLevel: confLevelOf(a, f.model.confLevel) });
    const warnings = [...one.warnings, ...zero.warnings];
    return {
      hazard_ratio: tableRows({ time: [...Array.from(f.model.times, text), "average"], estimate: r.mean, median: r.median, lower: r.lower, upper: r.upper }),
      note: 'one row per grid time and a last row "average"; estimate is the posterior mean of the ratio',
      ...(warnings.length ? { warnings } : {}),
    };
  }

  // ---- What is in a model

  #printed(f) {
    return f.kind === "classification" && !isExtended(f) ? f.model.summary({ labels: f.labels, probRuleClass: f.probRule }) : f.model.summary();
  }

  async summarize_model(a) {
    const f = this.#get(a), m = f.model;
    if (a.plot) {
      if (f.kind !== "regression") throw new ToolError(`plot: the plot of the fitted against the actual values is for regression models; this one is ${f.kind}`);
      this.#getWithData(a, "the plot of the fitted against the actual values", ["regression"]);
    }
    const s = this.#summary(a.model_id, f), printed = this.#printed(f);
    if (isExtended(f)) {
      // without the matrices: the confusion matrix is among the errors
      s.summary = { ...Object.fromEntries(Object.entries(m.summaryValues()).filter(([, v]) => !(v instanceof bm.Matrix))), ...f.errors };
      s.inclusion = m.tidy().slice(0, 20);
    } else if (PLAIN.includes(f.kind)) {
      const { rhat, rhat_of, sampling_error } = m.summaryValues();
      s.summary = defined({
        version: bm.engineVersion(), pred_type: f.kind, n: s.n, p: m.features.length, num_trees: m.numTrees, num_burn_in: s.num_burn_in, num_samples: m.numSamples,
        num_chains: s.num_chains, rhat, rhat_of, sampling_error,
        sigsq_mean: f.kind === "regression" ? mean(m.getSigsqs()) : undefined, ...f.errors,
        normality_p_val: printedNumber(printed, "normality of residuals:"), zero_mean_p_val: printedNumber(printed, "zero-mean noise:"),
      });
      const counts = m.getVarCountsOverChain(), shares = m.getVarPropsOverChain();
      s.inclusion = m.features.map((term, j) => ({ term, inclusion_proportion: shares[term], count: sum(Array.from(counts.column(j))) }))
        .sort((x, y) => y.count - x.count).slice(0, 20);
    }
    return withPlot(a, { ...s, printed_summary: printed.trimEnd() }, () => bm.plots.plotYVsYhat(m, f.X, f.y), 700, 700);
  }

  async variable_importance(a) {
    if (this.#get(a).kind === "multiclass") { // of the model's own forests, as in R: no other models, so no sd
      const own = this.#get(a), shares = own.model.investigateVarImportance();
      const rows = shares.features.map((name) => ({ predictor: name, inclusion_proportion: shares.mean[name] })).sort((x, y) => y.inclusion_proportion - x.inclusion_proportion);
      return withPlot(a, { importance: rows }, () => shares.figure(), widthFor(own));
    }
    const f = this.#getPlain(a, "variable_importance", [...PLAIN, "multiclass", "ordinal"]);
    const imp = await bm.investigateVarImportance(f.X, modelledOf(f), { numReplicates: a.num_replicates ?? 5, ...this.#response(f), ...this.#withoutTrees(f) });
    const importance = imp.features.map((name) => ({ predictor: name, inclusion_proportion: imp.mean[name], sd: imp.sd[name] }))
      .sort((x, y) => y.inclusion_proportion - x.inclusion_proportion);
    return withPlot(a, withScale(f, { importance }), () => imp.figure(), widthFor(f));
  }

  async variable_selection(a) {
    const f = this.#getPlain(a, "variable_selection", [...PLAIN, "ordinal"]);
    const numPermutations = a.num_permutations ?? 50;
    // as in R; the package gives those of an ordinal response, also as in R, a chain per thread, whatever numChains is
    const model = { ...this.#withoutTrees(f), ...(f.kind === "regression" ? { numChains: 1 } : {}), ...f.ordinal };
    const found = await bm.varSelectionByPermute(f.X, modelledOf(f), { numPermutations, numReplicates: a.num_replicates ?? 5, ...(f.ordinal ? {} : this.#response(f)), model });
    const answer = {
      selected_local: found.local, selected_global_max: found.globalMax, selected_global_se: found.globalSe,
      note: "local is the most inclusive rule, global_max the most conservative" +
        (numPermutations < 19 ? "; with fewer than 19 permutations no rule keeps its level of 5%: use more" : ""),
    };
    return withPlot(a, withScale(f, answer), () => found.figure(), widthFor(f), 800);
  }

  async importance_test(a) {
    const f = this.#getPlain(a, "importance_test", [...PLAIN, "multiclass", "ordinal"]);
    const tested = a.predictors?.length ? a.predictors : undefined, names = namesOf(f.model);
    const unknown = (tested ?? []).filter((name) => !names.includes(name));
    if (unknown.length) throw new ToolError(`predictors: the model has no predictor ${unknown.join(", ")}; it has ${names.join(", ")}`);
    if (f.probRule !== 0.5) throw new ToolError("importance_test compares classes at a probability of 0.5: fit the model without prob_rule_class");
    const ofClasses = f.kind === "multiclass", response = ofClasses ? { classification: true, ...f.multiclass } : this.#response(f);
    const t = await bm.covImportanceTest(f.X, modelledOf(f), { covariates: tested, numPermutations: a.num_permutations ?? 100, ...response, ...f.settings });
    const fits = ascending(t.permutedFits);
    const error = { multiclass: "the multiclass Brier score", ordinal: "the ranked probability score" }[f.kind] ??
      "the pseudo-R^2 for regression and the misclassification error for classification";
    const answer = {
      pval: t.pValue, observed_error_estimate: t.fit,
      permuted_error: Object.fromEntries([0, 5, 50, 95, 100].map((percent) => [`${percent}%`, quantile(fits, percent / 100)])),
      tested: tested ?? "all predictors (omnibus)",
      note: `the error is ${error}; a small pval means the predictors matter`,
    };
    return withPlot(a, withScale(f, answer), () => t.figure());
  }

  async error_assumptions(a) {
    const f = this.#getWithData(a, "error_assumptions", ["regression"]);
    if (hasAdditions(f) && a.plot) {
      throw new ToolError("plot: not for models with linear_covariates, random_intercepts, censoring, heteroskedastic noise or nonparametric_errors; call the tool without plot for the numbers");
    }
    const predicted = Array.from(await fittedOf(f)), y = modelledOf(f), residuals = predicted.map((v, i) => y[i] - v);
    const fitted = predicted.map((v) => Number(v.toPrecision(12))); // rows with the same trees, whose sums can differ in the last bit, share a bin
    const sorted = ascending(fitted);
    const ends = [...new Set(range(11).map((i) => quantile(sorted, i / 10)))];
    const last = Math.max(ends.length - 1, 1);
    const binOf = (v) => Math.min(Math.max(ends.findIndex((end) => v <= end), 1), last) - 1;
    const bins = fitted.map((v) => (v > ends.at(-1) ? last - 1 : binOf(v)));
    const short = (v) => String(Number(v.toPrecision(3)));
    const spread = range(last).flatMap((b) => {
      const inside = range(fitted.length).filter((i) => bins[i] === b);
      if (!inside.length) return [];
      return [{
        fitted_decile: `${b === 0 ? "[" : "("}${short(ends[b])},${short(ends[Math.min(b + 1, ends.length - 1)])}]`,
        mean_fitted: mean(inside.map((i) => fitted[i])), residual_sd: sd(inside.map((i) => residuals[i])), n: inside.length,
      }];
    });
    const normality = f.model.checkAssumptionErrorNormality({ plot: a.plot ?? false });
    const answer = {
      normality_pval: normality.table.find((row) => row.test === "shapiro_wilk").p_value, residual_sd: sd(residuals), residual_sd_by_fitted: spread,
      note: "a small normality_pval (Shapiro-Wilk) suggests non-normal errors; a residual_sd that grows or shrinks across deciles suggests heteroskedasticity: " +
        `try ${noiseAdvice(f)}`,
    };
    // the plots of the package's two checks; the test that is not shown is the quickest
    const figure = async () => stacked(normality.figure, (await withTrees(f, (trees) => trees.checkAssumptionHomoskedasticity(f.X, { tests: "white" }))).figure);
    return withPlot(a, withScale(f, answer), figure, 700, 900);
  }

  async error_density(a) {
    const f = this.#get(a, "error_density", ["regression"]);
    if (!(isExtended(f) && f.model.nonparametricErrors)) throw new ToolError("error_density is for models fitted with nonparametric_errors");
    const d = await f.model.getErrorDensity(defined({ grid: a.grid, confLevel: a.conf_level }));
    const [lower, upper] = [0, 1].map((j) => d.intervals.column(j));
    const rows = Array.from(d.grid, (error, i) => ({ error, density: d.density[i], lower: lower[i], upper: upper[i] }));
    return {
      density: a.grid === undefined ? rows.filter((_, i) => i % 10 === 0) : rows, error_sd: Math.sqrt(await withTrees(f, (trees) => mean(trees.getSigsqs()))),
      mean_num_clusters: mean(d.num_clusters),
      note: "density is the predictive density of an error; a normal density with standard deviation error_sd has its peak at 0 with the height 0.399 / error_sd",
    };
  }

  async check_assumption_homoskedasticity(a) {
    const f = this.#getPlain(a, "check_assumption_homoskedasticity", ["regression"]);
    const check = await withTrees(f, (trees) => trees.checkAssumptionHomoskedasticity(f.X, {
      ...(a.tests?.length ? { tests: a.tests } : {}), numPermutations: a.num_permutations ?? 50, seed: a.seed ?? 1, plot: a.plot ?? false,
    }));
    const answer = {
      tests: check.table,
      note: "statistic: n R^2 (df degrees of freedom) for breusch_pagan and white, the pseudo-R^2 of the BART model of the squared residuals for bart; " +
        `after a small p_value try ${noiseAdvice(f)}`,
    };
    return withPlot(a, withScale(f, answer), () => check.figure);
  }

  async check_assumption_independence(a) {
    const f = this.#getPlain(a, "check_assumption_independence", ["regression"]);
    const { X } = f, n = f.y.length;
    // A column of the training data by its name, or a value per training row
    const valuesOf = (argument) => {
      let given = a[argument];
      if (Array.isArray(given) && given.length === 1 && n !== 1) given = given[0];
      if (typeof given === "string") {
        if (!X.has(given)) throw new ToolError(`${argument} names no column of the training data: "${given}"; they are ${[...X.keys()].join(", ")}`);
        return X.get(given);
      }
      return tableOf({ [argument]: given }).get(argument);
    };
    const structures = {};
    if (a.order !== undefined) {
      structures.order = valuesOf("order");
      if (isText(structures.order)) throw new ToolError("order must be numeric (a time or a sequence number)");
    }
    if (a.groups !== undefined) structures.groups = valuesOf("groups");
    if (a.coordinates !== undefined) {
      let points = a.coordinates;
      if (points.length > 0 && points.every((v) => typeof v === "string")) {
        const unknown = points.filter((name) => !X.has(name));
        if (unknown.length) throw new ToolError(`coordinates names columns that the training data do not have: ${unknown.join(", ")}`);
        const columns = points.map((name) => X.get(name));
        points = range(n).map((i) => columns.map((column) => column[i]));
      } else points = points.map((point) => [point].flat());
      if (points.length !== n || new Set(points.map((point) => point.length)).size !== 1 || points.flat().some((v) => typeof v !== "number")) {
        throw new ToolError(`coordinates must be numeric, without missing values, with a row for each of the ${n} training rows`);
      }
      structures.coordinates = points;
    }
    if (Object.keys(structures).length === 0) throw new ToolError("give the structure along which rows could be dependent: order, groups or coordinates");
    for (const [name, values] of Object.entries(structures)) {
      if (values.length !== n) throw new ToolError(`${name} must have a value for each of the ${n} training rows; it has ${values.length}`);
      if (values.flat().some(isMissing)) throw new ToolError(`${name} must not have missing values`);
    }
    if (structures.groups && new Set(structures.groups).size < 2) throw new ToolError("groups must have at least two groups");
    const kNeighbors = a.k_neighbors ?? 8;
    if (structures.coordinates && kNeighbors >= n) throw new ToolError(`k_neighbors must be less than the number of rows, ${n}`);
    const check = await withTrees(f, (trees) =>
      trees.checkAssumptionIndependence({ ...structures, ...defined({ maxLag: a.max_lag }), kNeighbors, seed: a.seed ?? 1 }));
    return withScale(f, { tests: check.table, note: "a small p_value: the noise is not independent along that structure" });
  }

  // ---- The checks of fitted models: the engine says what a check cannot do

  // Whether each row of a column of the data is right-censored
  #censored(table, name) {
    const flags = columnOf(table, name, "censored_column");
    if (flags.some(isMissing)) throw new ToolError("censored_column: the column has missing values: drop those rows first");
    return flags.map((v) => (typeof v === "string" ? TRUE_TEXTS.includes(v) : v !== 0));
  }

  // The data that a check shall predict, as the package takes them (none: the folds of the training data), and what is to be said of them
  #checkedRows(f, a) {
    if (a.data === undefined && a.data_csv_path === undefined) {
      const idle = ["response", "exposure_column", "censored_column", "upper_column"].filter((name) => a[name] !== undefined);
      if (idle.length) throw new ToolError(`${idle.join(", ")}: only with data`);
      return [{}, {}];
    }
    if (a.response === undefined) throw new ToolError("response: with data, the column of the responses");
    if (a.censored_column !== undefined && a.upper_column !== undefined) throw new ToolError("give censored_column or upper_column, not both");
    const table = this.#frame(a), { X, warnings } = newPredictors(f.model.columns, table), y = columnOf(table, a.response, "response");
    const rows = { newData: X, newY: ["classification", "multiclass", "ordinal"].includes(f.kind) ? y.map((v) => (isMissing(v) ? null : text(v))) : y };
    if (a.exposure_column !== undefined) rows.newExposure = numbersOf(table, a.exposure_column, "exposure_column");
    if (a.censored_column !== undefined) rows.newYUpper = this.#censored(table, a.censored_column).map((c, i) => (c ? Infinity : y[i]));
    if (a.upper_column !== undefined) rows.newYUpper = numbersOf(table, a.upper_column, "upper_column");
    return [rows, warnings.length ? { warnings } : {}];
  }

  #settingsOfCheck(a) {
    return { kFolds: a.k_folds ?? 5, seed: a.seed ?? 1, confLevel: a.conf_level ?? 0.95, plot: false };
  }

  async check_calibration(a) {
    const f = this.#get(a), [rows, extra] = this.#checkedRows(f, a);
    const check = await f.model.checkCalibration(f.X ?? null, { ...rows, ...this.#settingsOfCheck(a) });
    const answer = check.bins
      ? { tests: check.table, bins: check.bins, calibration_error: check.calibrationError, note: CALIBRATED_CLASSES }
      : { tests: check.table, coverage: check.coverage.filter((row) => SHOWN_LEVELS.includes(row.level)), coverage_by_prediction: check.coverageByPrediction,
          pit_histogram: check.histogram, note: CALIBRATED_INTERVALS };
    const panels = check.bins ? new Set(check.table.map((row) => row.level)).size : 3;
    return withPlots(a, { ...answer, ...extra }, check, Math.max(600, 230 * panels));
  }

  // The densities of two models are compared row by row, so their training rows must be the same, in the same order
  #sameResponses(one, other) {
    if (one.y.length !== other.y.length) {
      throw new ToolError(`compare_with: the models are of ${one.y.length} and ${other.y.length} rows; both must be of the same rows and response`);
    }
    const differ = (v, w) => v.some((value, i) => text(value) !== text(w[i]));
    if (differ(one.y, other.y) || differ(one.yUpper ?? one.y, other.yUpper ?? other.y)) {
      throw new ToolError("compare_with: the models have different responses, or the same in another order; both must be of the same rows and response");
    }
  }

  async log_predictive_density(a) {
    const fits = [a.model_id, a.compare_with].filter((id) => id !== undefined).map((id) => this.#get({ model_id: id }));
    if (fits.length === 2 && a.data === undefined && a.data_csv_path === undefined && fits.every((f) => f.y)) this.#sameResponses(...fits);
    const found = [], answer = {};
    for (const f of fits) {
      const [rows, extra] = this.#checkedRows(f, a);
      found.push(await f.model.logPredictiveDensity(f.X ?? null, { ...rows, kFolds: a.k_folds ?? 5, seed: a.seed ?? 1 }));
      Object.assign(answer, extra);
    }
    Object.assign(answer, found[0].table[0]);
    if (found.length === 2) {
      const [one, other] = found.map((check) => Array.from(check.pointwise));
      const byRow = one.map((v, i) => v - other[i]), spread = sd(byRow);
      Object.assign(answer, { compared_with: found[1].table, difference: sum(byRow), difference_se: spread === null ? null : Math.sqrt(byRow.length) * spread });
    }
    return { ...answer, note: DENSITIES };
  }

  async check_posterior_predictive(a) {
    const f = this.#get(a);
    const given = { confLevel: a.conf_level ?? 0.95, seed: a.seed ?? 1, plot: false, ...(a.statistics?.length ? { statistics: a.statistics } : {}) };
    const check = await f.model.checkPosteriorPredictive(f.X ?? null, given);
    const answer = {
      statistics: check.table, note: "mean, lower and upper are of the simulated responses; a small p_value: the observed value is unusual among them",
    };
    return withPlots(a, answer, check, Math.max(600, 230 * check.table.length));
  }

  async check_survival_predictions(a) {
    const f = this.#get(a), given = defined({ times: a.times, numGroups: a.num_groups, logScale: a.log_scale }), extra = {};
    if (a.data !== undefined || a.data_csv_path !== undefined) {
      if (a.time === undefined || a.event === undefined) throw new ToolError("time and event: with data, the columns of the times and of the events");
      const table = this.#frame(a), { X, warnings } = newPredictors(f.model.columns, table);
      const events = columnOf(table, a.event, "event").map((v) => (typeof v === "string" ? { TRUE: 1, FALSE: 0 }[v] ?? NaN : v ?? NaN));
      Object.assign(given, { newData: X, newTime: numbersOf(table, a.time, "time"), newEvent: events });
      if (warnings.length) extra.warnings = warnings;
    } else if (a.time !== undefined || a.event !== undefined) throw new ToolError("time and event are for data");
    const check = await f.model.checkSurvivalPredictions(f.X ?? null, { ...given, ...this.#settingsOfCheck(a) });
    const answer = {
      summary: check.summary, risk_groups: check.riskGroups, brier: check.brier,
      note: "a scaled_brier of 0 or less: no better than the Kaplan-Meier curve; observed and expected are numbers of events by group of predicted risk, and a small p_value says " +
        "that they disagree",
      ...extra,
    };
    return withPlots(a, answer, check, 350, Math.max(300, 230 * new Set(check.curves.map((row) => row.group)).size));
  }

  async check_causal_assumptions(a) {
    const f = this.#get(a, "check_causal_assumptions", ["causal"]);
    const given = { ...without(this.#settingsOfCheck(a), "confLevel"), ...defined({ confLevel: a.conf_level }), estimand: a.estimand ?? "ATE" };
    const check = await f.model.checkCausalAssumptions(f.X ?? null, given);
    const answer = {
      overlap: check.overlap, balance: check.balance, sensitivity: check.sensitivity, benchmarks: check.benchmarks,
      note: "overlap: effective_n is the number of units after weighting, outside the number with a propensity score beyond the range of the other arm, " +
        "flagged the number that the overlap rule of the fit flags (num_flagged). bias_estimate and bias_interval, in units of the effect: the bias " +
        "that would move the estimate, or the end of its interval, to 0 (0: the interval contains it); compare their sizes with the bias that leaving " +
        "out each covariate would give (benchmarks: difference between the arms and effect on the response, in standard deviations; a positive bias " +
        "means that the effect would be estimated too large, a negative one too small)",
    };
    return withPlots(a, answer, check, 350, Math.max(350, 100 + 25 * check.balance.length), 350);
  }

  async check_systematic_error_regions(a) {
    const f = this.#get(a), [given, extra] = this.#checkedRows(f, a);
    if (a.search_in?.length) {
      const table = given.newData ? this.#frame(a) : f.X;
      const unknown = a.search_in.filter((name) => table && !table.has(name)); // of a loaded model without data the engine says what is missing
      if (unknown.length) throw new ToolError(`search_in: no column(s) ${unknown.join(", ")}`);
      if (table) given.searchIn = new Map(a.search_in.map((name) => [name, table.get(name)]));
    }
    const check = await f.model.checkSystematicErrorRegions(f.X ?? null, { ...given, maxDepth: a.max_depth ?? 2, ...this.#settingsOfCheck(a) });
    const answer = { regions: check.table, note: "mean_error is response minus prediction: positive where the model predicts too low" };
    return withPlots(a, withScale(f, { ...answer, ...extra }), check, Math.max(600, 100 + 80 * check.table.length));
  }

  async check_extrapolation(a) {
    const f = this.#get(a), { X, warnings } = newPredictors(f.model.columns, this.#frame(a));
    const check = await f.model.checkExtrapolation(f.X ?? null, X, { plot: false });
    const rows = check.table.map(({ dissimilarity, flagged, nearest, outside }, i) => ({ row: i + 1, dissimilarity, flagged, nearest_training_row: nearest + 1, outside }));
    const answer = {
      n: rows.length, num_flagged: rows.filter((row) => row.flagged).length, num_outside: rows.filter((row) => row.outside !== "").length, threshold: check.threshold,
      rows: rows.filter((row) => row.flagged || row.outside !== ""),
      note: "rows has the rows that are flagged (dissimilarity above threshold) or have predictors outside their training range (outside), numbered from 1 like the training rows",
      ...(warnings.length ? { warnings } : {}),
    };
    return withPlots(a, answer, check, 600);
  }

  async convergence_diagnostics(a) {
    const f = this.#get(a, "convergence_diagnostics", [...PLAIN, "ordinal"]);
    if (!f.X) throw new ToolError("a loaded model has no record of its chains: refit it with num_chains = 4 to check convergence");
    if (f.settings.numChains === 1) throw new ToolError("this model has one chain: refit with num_chains = 4 to check convergence");
    const { results: r } = await f.model.bartMachineConvergenceDiagnostics(f.X);
    const one = (name) => r[name][0], known = !Number.isNaN(one("converged")), good = known ? one("converged") === 1 : null;
    const table = tableRows({
      quantity: Array.from(r.quantity, (code, i) => (code === 3 ? `f(x_${r.row[i] + 1})` : QUANTITIES[code])),
      row: r.row.map((v) => v + 1), // from 1, as in R
      rhat: r.rhat, ess_bulk: r.ess_bulk, ess_tail: r.ess_tail, flag: Array.from(r.flag, (v) => v === 1),
      geweke_z_max: r.geweke_z_max, geweke_flag: Array.from(r.geweke_flag, (v) => v === 1),
    });
    const heldOut = "; compare settings by their held-out error (cross_validate where it takes the model, or predict at rows left out of the fit), not by R-hat";
    const advice = good === null ? "R-hat not available: each chain needs at least 4 draws after burn-in" : good ? "converged"
      : `not converged, which is common for BART: a longer burn-in can predict better or worse${r.censored ? "" : heldOut}`;
    const answer = {
      converged: good, max_rhat: one("max_rhat"), rhat_threshold: one("rhat_threshold"), num_chains: one("num_chains"), draws_per_chain: one("draws_per_chain"),
      diagnostics: table.slice(0, MAX_DIAGNOSTICS), advice,
    };
    return withPlot(a, withScale(f, answer), () => withTrees(f, (trees) => bm.plots.plotConvergenceDiagnostics(trees)), 1000, 750);
  }

  async partial_dependence(a) {
    const f = this.#getPlain(a, "partial_dependence", [...PLAIN, "ordinal"]);
    const name = a.predictor, level = confLevelOf(a);
    const numeric = f.model.columns.filter((c) => c.levels === null).map((c) => c.name);
    const group = f.ordinal?.randomIntercepts; // not among the predictors of the trees
    const indicators = new Map(f.model.columns.filter((c) => c.name !== group).flatMap((c) => (c.levels ?? []).map((v) => [`${c.name}_${v}`, [c.name, v]])));
    let x;
    if (numeric.includes(name)) x = f.X.get(name).filter((v) => !isMissing(v));
    else if (indicators.has(name)) {
      const [column, value] = indicators.get(name);
      x = f.X.get(column).filter((v) => !isMissing(v)).map((v) => Number(v === value));
    } else throw new ToolError(`predictor: "${name}" is not one of ${[...numeric, ...indicators.keys()].join(", ")}`);
    const sorted = ascending(x);
    const values = [...new Set(bm.plots.PD_QUANTILES.map((share) => quantile(sorted, share)))];
    if (values.length < 2) throw new ToolError(`"${name}" has the same value at all the quantiles: there is no dependence to show`);
    const options = { confLevel: level, plot: a.plot ?? false };
    // the averages of values x draws, with their intervals
    const band = (draws) => values.map((value, i) => {
      const row = ascending(draws(i));
      return { value, average_prediction: mean(draws(i)), lower: quantile(row, (1 - level) / 2), upper: quantile(row, 1 - (1 - level) / 2) };
    });
    if (f.kind === "ordinal") {
      const { averages, latent, figure } = await f.model.pdPlot(f.X, name, values, options), [n, numDraws] = averages.dims;
      const ofLevel = (c) => (i) => Float64Array.from({ length: numDraws }, (_, d) => averages.data[i + n * (d + numDraws * c)]);
      const answer = {
        predictor: name,
        partial_dependence: f.ordinal.levels.flatMap((of, c) => band(ofLevel(c)).map((row) => ({ level: of, ...row }))),
        latent: band((i) => latent.row(i)), note: ORDINAL_DEPENDENCE,
      };
      return withPlot(a, answer, () => figure);
    }
    const { averages, figure } = await withTrees(f, (trees) => trees.pdPlot(f.X, name, values, options));
    const answer = {
      predictor: name,
      partial_dependence: band((i) => averages.row(i)),
      ...(f.kind === "classification" ? { note: `on the probit scale of the probability of "${f.labels[0]}"` } : {}),
      ...(f.log ? { note: "the average prediction of log(y): a difference of d between two values multiplies y by exp(d)" } : {}),
    };
    return withPlot(a, withScale(f, answer), () => figure);
  }

  async cross_validate(a) {
    const table = this.#frame(a);
    const column = columnOf(table, a.response, "response");
    const X = predictorsOf(table, undefined, [a.response]);
    this.#complete(column);
    const numFolds = a.k_folds ?? 5;
    this.#checkFolds(numFolds, column.length);
    const settings = { numTrees: 50, ...bartSettings(a) };
    const noise = ["heteroskedastic", "log_density"].filter((name) => a[name]);
    const via = a.summarize_posterior_via ?? "mean";
    if (a.ordered_levels !== undefined) {
      if (via !== "mean") throw new ToolError("summarize_posterior_via is for regression models; this one is ordinal");
      if (noise.length) throw new ToolError(`${noise.join(", ")}: only for a regression`);
      wantsQuantile(a, false);
      wantsLog(a, column, false);
      const { y, ordinal } = this.#ordered(column, a, this.#parts(a, table, X)), { levels } = ordinal;
      const { predictions: p, errors } = await bm.kFoldCv(X, y, {}, { kFolds: numFolds, ...ordinal, ...settings });
      const counts = levels.map(() => levels.map(() => 0));
      y.forEach((v, i) => counts[levels.indexOf(v)][largest(levels.map((_, c) => p.data[i + y.length * c]))]++);
      const one = (name) => [name, errors[name][0]];
      return {
        task: "ordinal", confusion_matrix: confusionRows(levels, counts),
        ...Object.fromEntries(["misclassification_error", "ranked_probability_score", "brier_score", "log_loss"].map(one)),
      };
    }
    const onlyOrdinal = ORDINAL_PARTS.filter((name) => a[name] !== undefined);
    if (onlyOrdinal.length) {
      throw new ToolError(`${onlyOrdinal.join(", ")}: cross_validate takes these for an ordinal model only: give ordered_levels, the levels of the response from lowest to highest`);
    }
    let f = { kind: "regression", labels: [], y: column };
    const labelled = this.#labelled(column), quantile = wantsQuantile(a, !labelled), given = wantsLog(a, column, !labelled) ? { responseTransform: "log" } : {};
    if (noise.length && labelled) throw new ToolError(`${noise.join(", ")}: only for a regression`);
    if (via !== "mean" && labelled) throw new ToolError("summarize_posterior_via is for regression models; this one is classification");
    if (noise.length && a.quantile !== undefined) {
      throw new ToolError(`quantile does not take ${noise.join(", ")}: a quantile model is not one of the distribution of the response`);
    }
    const more = { ...noiseOf(a), ...(a.log_density ? { lossFunction: "log_density" } : {}), ...(via === "mean" ? {} : { summarizePosteriorVia: via }) };
    if (labelled) {
      const classes = this.#classes(column);
      if (classes.length > 2) return { task: "multiclass", ...(await this.#outOfFold(X, column, classes, settings, numFolds)) };
      f = { kind: "classification", labels: this.#labels(classes), probRule: 0.5, y: column.map(text) };
    }
    const { predictions, errors, unreliableMeans: counts } = await bm.kFoldCv(X, f.y, {}, { kFolds: numFolds, ...this.#response(f), ...settings, ...given, ...quantile, ...more });
    if (a.quantile !== undefined) return { task: f.kind, ...Object.fromEntries(QUANTILE_ERRORS.map((name) => [name, errors[name][0]])), ...quantile };
    return {
      task: f.kind, ...this.#errors(f, f.y, predictions.column(0)), ...(a.log_density ? { log_density: errors.log_density[0] } : {}),
      ...(given.responseTransform ? { response_transform: "log", scale: "y: the errors of predictions of y, which compare with those of a model of y" } : {}),
      ...(counts?.[0] > 0 ? { warnings: [unreliableMeans(counts[0])] } : {}),
    };
  }

  async linearity_test(a) {
    const table = this.#frame(a);
    const y = numbersOf(table, a.response, "response");
    const X = predictorsOf(table, a.predictors, [a.response]);
    const t = await bm.linearityTest(X, y, { numPermutations: a.num_permutations ?? 100, ...bartSettings(a) });
    const answer = {
      pval: t.pValue, observed_error_estimate: t.fit,
      note: "a small pval means BART finds structure in the linear model's residuals, i.e. the relationship is not linear",
    };
    return withPlot(a, answer, () => t.figure());
  }

  // ---- Files

  async save_model(a) {
    const f = this.#get(a);
    writeFileSync(a.path, f.model.toBytes());
    const out = { saved: a.path, format: "bart" };
    if (f.kind === "causal" && f.model instanceof bm.BcfModel) {
      out.note = "a causal model of method bcf is saved as its Bayesian causal forest: it loads as a model of kind bcf";
    }
    if (f.kind === "classification" && !isExtended(f)) { // the file of a model with additions has its labels
      out.class_labels = f.labels;
    }
    return out;
  }

  async load_model(a) {
    if (!isFile(a.path)) throw new ToolError(`path: no file at ${a.path}`);
    const bytes = readFileSync(a.path);
    if (bytes.subarray(0, 8).toString("latin1") !== MAGIC) {
      throw new ToolError(`the file is not a bartMachine model file; if it is an RDS file, ${R_SERVER.replace("has it", "reads it")}`);
    }
    let model;
    try {
      model = bm.fromBytes(bytes);
    } catch (e) {
      throw new ToolError(`the model cannot be loaded: ${e.message}`);
    }
    const given = a.class_labels;
    if (model instanceof bm.BartMachine && model.classification) {
      if (given && (given.length !== 2 || given[0] === given[1])) {
        throw new ToolError("class_labels must be the two labels, the one whose probability the model predicts first");
      }
      if (given) { // for a file without labels; those that contradict the file are an error
        try {
          model = bm.fromBytes(bytes, { classes: [given[1], given[0]] });
        } catch (e) {
          throw new ToolError(`the model cannot be loaded: ${e.message}`);
        }
      }
      const labels = model.classes && [model.classes[1], model.classes[0]];
      const out = this.#add({ model, kind: "classification", labels: labels ?? ["1", "0"] });
      return labels ? out : { ...out, note: "the file has no class labels, so they are 1 (whose probability is predicted) and 0: give class_labels for others" };
    }
    if (given) throw new ToolError("class_labels is only for a classification of two classes");
    if (model instanceof bm.ExtendedModel) {
      const labels = model.classification ? [...model.classes].reverse().map(text) : [];
      return this.#add({ model, kind: model.ordinal ? "ordinal" : model.classification ? "classification" : "regression", labels, log: model.logResponse });
    }
    return this.#add({ model, kind: model instanceof bm.BartMachine ? "regression" : model instanceof bm.MulticlassModel ? "multiclass" : model.kind });
  }

  async list_models() {
    return [...this.#models].map(([id, f]) => this.#summary(id, f));
  }
}
