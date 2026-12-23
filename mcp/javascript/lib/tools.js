// The tools, on the package bartmachine. Their names, arguments and answers are those of the R server (bartMachine/inst/mcp/bartmachine_mcp.R) and of the
// Python server (mcp/python/src/bartmachine_mcp/tools.py), whose structure this file follows; tools.json is a copy of the Python server's.
import { readFileSync, realpathSync, writeFileSync } from "node:fs";

import {
  byBytes, columnOf, historiesOf, isFile, isMissing, isText, newPredictors, numbersOf, numRows, predictorsOf, tableOf, text, ToolError, writeCsv,
} from "./data.js";
import bm from "./engine.js";
import { pngOf } from "./png.js";

export const DEFINITIONS = JSON.parse(readFileSync(new URL("./tools.json", import.meta.url), "utf8"));
export const engineVersion = bm.engineVersion;

const R_SERVER = 'the R server has it (Rscript -e "bartMachine::mcp_serve()")';
/** Tools that only the R server has */
export const NOT_HERE = new Set(["check_assumption_homoskedasticity", "check_assumption_independence"]);
const R_ARGUMENTS = {
  fit_model: {
    ordered_levels: "ordinal models", ordinal_link: "ordinal models", censored_column: "censored regression", upper_column: "censored regression",
    heteroskedastic: "heteroskedastic noise", linear_covariates: "a linear part", random_intercepts: "random intercepts",
  },
  predict: { times: "survival curves of a censored regression", log_scale: "survival curves of a censored regression" },
  load_model: { allow_rds: "reading RDS files" },
};
const R_VALUES = { "fit_causal method bcf": "the Bayesian causal forest", "save_model format rds": "the format rds" };

// The options of the fits: their names in the tools and in the package
const BART_OPTIONS = {
  num_trees: "numTrees", num_burn_in: "numBurnIn", num_samples: "numSamples", num_chains: "numChains", seed: "seed", k: "k", alpha: "alpha", beta: "beta", q: "q",
  nu: "nu", sparse: "sparse", use_missing_data: "useMissingData", missing_indicators: "missingIndicators",
};
// The quantities of the convergence diagnostics by the package's codes, under R's names; 3 is f(x) at a training row
const QUANTITIES = ["sigsq", "k", "num_leaves"];
const MAX_DIAGNOSTICS = 20; // lines of the table in an answer, as in R's server
const MAGIC = "BARTMOD\n";
const PLAIN = ["regression", "classification"];

/** The answer of a tool with its plot, as a PNG file */
export class Drawn {
  constructor(answer, png) {
    this.answer = answer;
    this.png = png;
  }
}
// The answer, and the figure if the call asks for it: not by default, since an image costs the client far more than the numbers
const withPlot = async (a, answer, figure, width = 800, height = 600) => (a.plot ? new Drawn(answer, pngOf((await figure()).pixels({ width, height }))) : answer);
// Figures one above the other, as one picture
const stacked = (...figures) => ({
  pixels({ width, height }) {
    const parts = figures.map((figure) => figure.pixels({ width, height: Math.floor(height / figures.length) }));
    const data = new Uint8ClampedArray(sum(parts.map((part) => part.data.length)));
    let at = 0;
    for (const part of parts) {
      data.set(part.data, at);
      at += part.data.length;
    }
    return { data, width, height: sum(parts.map((part) => part.height)) };
  },
});
// Room for a name per predictor under the axis
const widthFor = (f) => Math.min(1600, Math.max(800, 100 + 20 * f.model.features.length));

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
    if (wanted.type === "array" && wanted.items.type === "string") value = value.map(text);
    if (wanted.enum && !wanted.enum.includes(value)) throw new ToolError(`${name} must be one of ${wanted.enum.join(", ")}`);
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

/** The models that this process holds, under the ids that the fit tools return, and the tools that work on them */
export class Session {
  // id -> { model, kind, labels, probRule, X, y, settings, errors }. labels: of a classification, the class whose probability is predicted, and the other.
  // Models that were loaded have no X, y, settings and errors.
  #models = new Map();
  #savedLabels = new Map(); // class labels of models saved in this session, by file
  #count = 0;

  async call(name, given) {
    if (NOT_HERE.has(name)) throw new ToolError(`${name} is not available in this server; ${R_SERVER}`);
    return this[name](checked(name, given));
  }

  // ---- Models

  #add(fitted) {
    const f = { labels: [], probRule: 0.5, settings: {}, errors: {}, ...fitted };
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
    if (!f.X) throw new ToolError(`${tool} needs the training data, which a loaded model does not have: fit the model again`);
    return f;
  }

  // The settings for the functions that fit more models of the same data with numbers of trees of their own
  #withoutTrees(f) {
    return without(f.settings, "numTrees");
  }

  // How the functions of the package shall take the response
  #response(f) {
    return f.kind === "classification" ? { classification: true, positiveClass: f.labels[0] } : { classification: false };
  }

  #summary(id, f) {
    const m = f.model;
    if ([...PLAIN, "multiclass"].includes(f.kind)) {
      const names = namesOf(m);
      const s = {
        model_id: id, kind: f.kind, task: f.kind, n: f.X && numRows(f.X), num_predictors: names.length, predictors: names, num_trees: m.numTrees,
        num_burn_in: f.X && (f.settings.numBurnIn ?? 250), num_samples: m.numSamples, num_chains: f.settings.numChains,
      };
      if (f.kind === "regression") {
        Object.assign(s, { training_rmse: f.errors.rmse, training_pseudo_r2: f.errors.PseudoRsq, sigma_estimate: Math.sqrt(mean(m.getSigsqs())) });
      } else {
        Object.assign(s, f.kind === "multiclass" ? { classes: m.classes.map(text), multiclass_method: m.method } : { target_level: f.labels[0] });
        s.training_misclassification = f.errors.misclassification_error;
      }
      return defined(s);
    }
    const numbers = m.summaryValues();
    const one = (name) => numbers[name][0];
    const s = { model_id: id, kind: f.kind, num_samples: m.numSamples };
    if (f.kind === "causal") Object.assign(s, { method: "s_learner", estimates: tableRows(m.estimates()), num_flagged: one("num_flagged") });
    else if (f.kind === "hurdle") Object.assign(s, { n: one("num_rows"), num_zeros: one("num_zeros"), log_transform: one("log_transform") !== 0 });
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
    const X = predictorsOf(table, a.predictors, [a.response]);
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
    const probRule = a.prob_rule_class ?? 0.5;
    if (task === "regression" || (task === "auto" && !this.#labelled(column))) {
      if (isText(column)) throw new ToolError(`regression needs a numeric response; "${a.response}" is not`);
      notMulticlass();
      if (a.prob_rule_class !== undefined) throw new ToolError("prob_rule_class is for a response of two classes");
      return this.#add(await this.#fitPlain({ kind: "regression", labels: [], probRule, X, y: column, settings }, a));
    }
    const classes = this.#classes(column);
    if (classes.length === 2) {
      notMulticlass();
      return this.#add(await this.#fitPlain({ kind: "classification", labels: this.#labels(classes), probRule, X, y: column.map(text), settings }, a));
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
    return this.#add({ model, kind: "multiclass", X, y: column, settings, errors });
  }

  #firstOf(result) {
    return (result.data ?? result)[0];
  }

  async #fitPlain(f, a) {
    if (a.tune) Object.assign(f.settings, await this.#tune(f, a.k_folds ?? 5));
    f.model = await bm.bartMachine(f.X, f.y, { ...this.#response(f), ...f.settings });
    f.errors = this.#errors(f, await f.model.predict(f.X));
    return f;
  }

  // Of predictions of the training response
  #errors(f, prediction) {
    if (f.kind === "regression") return bm.regressionErrors(f.y, prediction);
    const { counts, misclassification_error, brier_score, log_loss } = bm.classificationErrors(f.y.map((v) => v === f.labels[0]), prediction, { probRuleClass: f.probRule });
    return { confusion_matrix: confusionRows(f.labels, counts), misclassification_error, brier_score, log_loss };
  }

  // R's bartMachineCV: the grid point with the smallest out-of-fold RMSE or Brier score
  async #tune(f, kFolds) {
    this.#checkFolds(kFolds, f.y.length);
    const trees = f.settings.numTrees === undefined ? [50, 200] : [f.settings.numTrees];
    const grid = f.kind === "regression"
      ? [2, 3, 5].flatMap((k) => [[3, 0.9], [3, 0.99], [10, 0.75]].flatMap(([nu, q]) => trees.map((numTrees) => ({ numTrees, nu, q, k }))))
      : trees.map((numTrees) => ({ numTrees })); // the sampler finds k itself (sampleK, the default for classification)
    const { predictions } = await bm.kFoldCv(f.X, f.y, grid, { kFolds, ...this.#response(f), ...this.#withoutTrees(f) });
    const loss = f.kind === "regression" ? "rmse" : "brier_score";
    const losses = grid.map((_, j) => this.#errors(f, predictions.column(j))[loss]);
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
    const given = defined({ propensity: a.propensity, excludeFlagged: a.exclude_flagged });
    let y = column;
    if (isText(column)) {
      const levels = classesOf(column);
      if (levels.length !== 2) throw new ToolError(`response: the outcome must be numeric or have two values; it has ${levels.length}`);
      const event = a.event_level ?? levels[1];
      if (!levels.includes(event)) throw new ToolError(`event_level must be one of ${levels.join(", ")}`);
      Object.assign(given, { binary: true, eventLevel: event });
      y = column.map((v) => Number(v === event));
    } else if (a.event_level !== undefined) throw new ToolError("event_level is only for a text or boolean response");
    const model = await bm.bartMachineCausal(X, treated.map((v) => Number(v === groups[1])), y, { confLevel: confLevelOf(a), ...given, ...bartSettings(a) });
    return this.#add({ model, kind: "causal" });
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
    return this.#add({ model, kind: competing ? "competing_risks" : "survival" });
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
    return this.#add({ model, kind: "hurdle" });
  }

  // ---- Predictions

  async predict(a) {
    const f = this.#get(a), m = f.model;
    const table = this.#frame(a);
    const { X, warnings } = newPredictors(m.columns, table);
    const extra = warnings.length ? { warnings } : {};
    const kindsOf = {
      intervals: ["regression"], type: ["classification", "multiclass"], rmst_horizon: ["survival", "competing_risks"], propensity_column: ["causal"],
      end_time: ["recurrent"], event_times: ["recurrent"], event_times_column: ["recurrent"],
    };
    for (const [name, kinds] of Object.entries(kindsOf)) {
      if (a[name] !== undefined && !kinds.includes(f.kind) && a[name] !== "none") {
        throw new ToolError(`${name} is for ${kinds.join(" or ")} models; this one is ${f.kind}`);
      }
    }
    const confLevel = confLevelOf(a), asClass = a.type === "class";
    let rows, note;
    if (f.kind === "regression") {
      const columns = { prediction: await m.predict(X) };
      const intervals = a.intervals ?? "none";
      if (intervals !== "none") {
        const ends = await (intervals === "credible" ? m.calcCredibleIntervals(X, { confLevel }) : m.calcPredictionIntervals(X, { confLevel }));
        const prefix = intervals === "credible" ? "ci" : "pi";
        Object.assign(columns, { [`${prefix}_lower`]: ends.column(0), [`${prefix}_upper`]: ends.column(1) });
      }
      [rows, note] = [tableRows(columns), "posterior mean of f(x)"];
    } else if (f.kind === "classification") {
      const p = Array.from(await m.predict(X));
      [rows, note] = asClass
        ? [p.map((v) => ({ prediction: f.labels[v > f.probRule ? 0 : 1] })), "predicted class"]
        : [p.map((v) => ({ prediction: v })), `probability of "${f.labels[0]}"`];
    } else if (f.kind === "multiclass") {
      const p = (await m.predict(X)).toArrays(), classes = m.classes.map(text);
      [rows, note] = asClass
        ? [p.map((row) => ({ prediction: classes[largest(row)] })), "predicted class (the most probable)"]
        : [p.map((row) => Object.fromEntries(classes.map((c, j) => [c, row[j]]))), "probability of each class (one column per class)"];
    } else if (f.kind === "causal") {
      const propensity = a.propensity_column === undefined ? undefined : numbersOf(table, a.propensity_column, "propensity_column");
      const r = await m.predict(X, defined({ newPropensity: propensity, confLevel }));
      rows = summaryRows(r, "cate").map((row, i) => ({ ...row, mu_0: r.mu_0[i], mu_1: r.mu_1[i] }));
      note = "conditional average treatment effect at each row (estimate, sd, interval), and the predicted outcome without (mu_0) and with (mu_1) treatment";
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
    } else return this.#curves(f, a, X, confLevel, extra);
    if (a.output_csv_path !== undefined) {
      writeCsv(a.output_csv_path, rows);
      return { rows: rows.length, columns: Object.keys(rows[0]), written_to: a.output_csv_path, prediction_is: note, ...without(extra, "records") };
    }
    return { prediction_is: note, predictions: rows, ...extra };
  }

  // Predictions of survival and competing risks
  async #curves(f, a, X, confLevel, extra) {
    const r = await f.model.predict(X, defined({ rmstHorizon: a.rmst_horizon, confLevel }));
    const times = r.times, n = numRows(X), causes = f.kind === "competing_risks" ? range(f.model.numEvents) : [];
    const parts = { "": "mean", _lower: "lower", _upper: "upper" };
    const out = {
      prediction_is: "survival curves: survival[row][time] at the grid times; also median survival (null: the curve stays above 1/2) and RMST per row",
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
      const { median_survival, rmst, rmst_horizon } = out;
      return {
        rows: rows.length, columns: Object.keys(rows[0]), written_to: a.output_csv_path, prediction_is: "survival curves, a line per row and grid time",
        median_survival, rmst, rmst_horizon, ...extra,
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
    return f.kind === "classification" ? f.model.summary({ labels: f.labels, probRuleClass: f.probRule }) : f.model.summary();
  }

  async summarize_model(a) {
    const f = this.#get(a), m = f.model;
    if (a.plot) {
      if (f.kind !== "regression") throw new ToolError(`plot: the plot of the fitted against the actual values is for regression models; this one is ${f.kind}`);
      this.#getWithData(a, "the plot of the fitted against the actual values", ["regression"]);
    }
    const s = this.#summary(a.model_id, f), printed = this.#printed(f);
    if (PLAIN.includes(f.kind)) {
      s.summary = defined({
        version: bm.engineVersion(), pred_type: f.kind, n: s.n, p: m.features.length, num_trees: m.numTrees, num_burn_in: s.num_burn_in, num_samples: m.numSamples,
        num_chains: s.num_chains, rhat: m.convergence().rhat, rhat_of: f.kind === "regression" ? "sigsq" : "num leaves",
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
    const f = this.#getWithData(a, "variable_importance", PLAIN);
    const imp = await bm.investigateVarImportance(f.X, f.y, { numReplicates: a.num_replicates ?? 5, ...this.#response(f), ...this.#withoutTrees(f) });
    const importance = imp.features.map((name) => ({ predictor: name, inclusion_proportion: imp.mean[name], sd: imp.sd[name] }))
      .sort((x, y) => y.inclusion_proportion - x.inclusion_proportion);
    return withPlot(a, { importance }, () => imp.figure(), widthFor(f));
  }

  async variable_selection(a) {
    const f = this.#getWithData(a, "variable_selection", PLAIN);
    const numPermutations = a.num_permutations ?? 50;
    const model = { ...this.#withoutTrees(f), ...(f.kind === "regression" ? { numChains: 1 } : {}) }; // as in R
    const found = await bm.varSelectionByPermute(f.X, f.y, { numPermutations, numReplicates: a.num_replicates ?? 5, ...this.#response(f), model });
    const answer = {
      selected_local: found.local, selected_global_max: found.globalMax, selected_global_se: found.globalSe,
      note: "local is the most inclusive rule, global_max the most conservative" +
        (numPermutations < 19 ? "; with fewer than 19 permutations no rule keeps its level of 5%: use more" : ""),
    };
    return withPlot(a, answer, () => found.figure(), widthFor(f), 800);
  }

  async importance_test(a) {
    const f = this.#getWithData(a, "importance_test", PLAIN);
    const tested = a.predictors?.length ? a.predictors : undefined, names = namesOf(f.model);
    const unknown = (tested ?? []).filter((name) => !names.includes(name));
    if (unknown.length) throw new ToolError(`predictors: the model has no predictor ${unknown.join(", ")}; it has ${names.join(", ")}`);
    if (f.probRule !== 0.5) throw new ToolError("importance_test compares classes at a probability of 0.5: fit the model without prob_rule_class");
    const t = await bm.covImportanceTest(f.X, f.y, { covariates: tested, numPermutations: a.num_permutations ?? 100, ...this.#response(f), ...f.settings });
    const fits = ascending(t.permutedFits);
    const answer = {
      pval: t.pValue, observed_error_estimate: t.fit,
      permuted_error: Object.fromEntries([0, 5, 50, 95, 100].map((percent) => [`${percent}%`, quantile(fits, percent / 100)])),
      tested: tested ?? "all predictors (omnibus)",
      note: "the error is the pseudo-R^2 for regression and the misclassification error for classification; a small pval means the predictors matter",
    };
    return withPlot(a, answer, () => t.figure());
  }

  async error_assumptions(a) {
    const f = this.#getWithData(a, "error_assumptions", ["regression"]);
    const predicted = Array.from(await f.model.predict(f.X)), residuals = predicted.map((v, i) => f.y[i] - v);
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
    const answer = {
      normality_pval: printedNumber(this.#printed(f), "normality of residuals:"), residual_sd: sd(residuals), residual_sd_by_fitted: spread,
      note: "a small normality_pval (Shapiro-Wilk, to 5 decimals) suggests non-normal errors; a residual_sd that grows or shrinks across deciles suggests heteroskedasticity",
    };
    // the plots of the package's two checks; the test that is not shown is the quickest
    const figure = async () => stacked(f.model.checkAssumptionErrorNormality().figure, (await f.model.checkAssumptionHomoskedasticity(f.X, { tests: "white" })).figure);
    return withPlot(a, answer, figure, 700, 900);
  }

  async convergence_diagnostics(a) {
    const f = this.#get(a, "convergence_diagnostics", PLAIN);
    if (!f.X) throw new ToolError("a loaded model has no record of its chains: refit it with num_chains = 4 to check convergence");
    if (f.settings.numChains === 1) throw new ToolError("this model has one chain: refit with num_chains = 4 to check convergence");
    const r = (await f.model.bartMachineConvergenceDiagnostics(f.X)).results;
    const one = (name) => r[name][0], known = !Number.isNaN(one("converged")), good = known ? one("converged") === 1 : null;
    const table = tableRows({
      quantity: Array.from(r.quantity, (code, i) => (code === 3 ? `f(x_${r.row[i] + 1})` : QUANTITIES[code])),
      row: r.row.map((v) => v + 1), // from 1, as in R
      rhat: r.rhat, ess_bulk: r.ess_bulk, ess_tail: r.ess_tail, flag: Array.from(r.flag, (v) => v === 1),
      geweke_z_max: r.geweke_z_max, geweke_flag: Array.from(r.geweke_flag, (v) => v === 1),
    });
    const answer = {
      converged: good, max_rhat: one("max_rhat"), rhat_threshold: one("rhat_threshold"), num_chains: one("num_chains"), draws_per_chain: one("draws_per_chain"),
      diagnostics: table.slice(0, MAX_DIAGNOSTICS), advice: good ? "converged" : "not converged: refit with larger num_burn_in and num_samples",
    };
    return withPlot(a, answer, () => bm.plots.plotConvergenceDiagnostics(f.model), 1000, 750);
  }

  async partial_dependence(a) {
    const f = this.#getWithData(a, "partial_dependence", PLAIN);
    const name = a.predictor, level = confLevelOf(a);
    const numeric = f.model.columns.filter((c) => c.levels === null).map((c) => c.name);
    const indicators = new Map(f.model.columns.flatMap((c) => (c.levels ?? []).map((v) => [`${c.name}_${v}`, [c.name, v]])));
    let x;
    if (numeric.includes(name)) x = f.X.get(name).filter((v) => !isMissing(v));
    else if (indicators.has(name)) {
      const [column, value] = indicators.get(name);
      x = f.X.get(column).filter((v) => !isMissing(v)).map((v) => Number(v === value));
    } else throw new ToolError(`predictor: "${name}" is not one of ${[...numeric, ...indicators.keys()].join(", ")}`);
    const sorted = ascending(x);
    const values = [...new Set(bm.plots.PD_QUANTILES.map((share) => quantile(sorted, share)))];
    if (values.length < 2) throw new ToolError(`"${name}" has the same value at all the quantiles: there is no dependence to show`);
    const { averages: draws, figure } = await f.model.pdPlot(f.X, name, values, { confLevel: level, plot: a.plot ?? false });
    const answer = {
      predictor: name,
      partial_dependence: values.map((value, i) => {
        const row = ascending(draws.row(i));
        return { value, average_prediction: mean(draws.row(i)), lower: quantile(row, (1 - level) / 2), upper: quantile(row, 1 - (1 - level) / 2) };
      }),
      ...(f.kind === "classification" ? { note: `on the probit scale of the probability of "${f.labels[0]}"` } : {}),
    };
    return withPlot(a, answer, () => figure);
  }

  async cross_validate(a) {
    const table = this.#frame(a);
    const column = columnOf(table, a.response, "response");
    const X = predictorsOf(table, undefined, [a.response]);
    this.#complete(column);
    const numFolds = a.k_folds ?? 5;
    this.#checkFolds(numFolds, column.length);
    const settings = { numTrees: 50, ...bartSettings(a) };
    let f = { kind: "regression", labels: [], y: column };
    if (this.#labelled(column)) {
      const classes = this.#classes(column);
      if (classes.length > 2) return { task: "multiclass", ...(await this.#outOfFold(X, column, classes, settings, numFolds)) };
      f = { kind: "classification", labels: this.#labels(classes), probRule: 0.5, y: column.map(text) };
    }
    const { predictions } = await bm.kFoldCv(X, f.y, {}, { kFolds: numFolds, ...this.#response(f), ...settings });
    return { task: f.kind, ...this.#errors(f, predictions.column(0)) };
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
    if (f.kind === "classification") {
      out.class_labels = f.labels;
      this.#savedLabels.set(realpathSync(a.path), f.labels);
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
      // the package has them, the tools of this server do not yet
      if (model instanceof bm.BcfModel || model instanceof bm.ExtendedModel) throw new Error(`its kind is ${model.kind}`);
    } catch (e) {
      throw new ToolError(`the model cannot be loaded here: ${e.message}. Models that only R fits (Bayesian causal forests, ordinal, censored, ...) load in the R server`);
    }
    const given = a.class_labels;
    if (model instanceof bm.BartMachine && model.classification) {
      if (given && (given.length !== 2 || given[0] === given[1])) {
        throw new ToolError("class_labels must be the two labels, the one whose probability the model predicts first");
      }
      const labels = given ?? this.#savedLabels.get(realpathSync(a.path));
      const out = this.#add({ model, kind: "classification", labels: labels ?? ["1", "0"] });
      return labels ? out : { ...out, note: "the file has no class labels, so they are 1 (whose probability is predicted) and 0: give class_labels for others" };
    }
    if (given) throw new ToolError("class_labels is only for a classification of two classes");
    return this.#add({ model, kind: model instanceof bm.BartMachine ? "regression" : model instanceof bm.MulticlassModel ? "multiclass" : model.kind });
  }

  async list_models() {
    return [...this.#models].map(([id, f]) => this.#summary(id, f));
  }
}
