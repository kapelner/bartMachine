// The package's functions, for the addon of Node and for WebAssembly alike. core: what src/addon.cpp or lib/wasm.js gives; io: reading and writing files and the
// default number of threads.

/** An error of the engine. code: "INVALID" (a wrong argument), "INTERRUPTED" (onProgress returned false) or "FAILED". */
export class BartError extends Error {
  constructor(message, code) {
    super(message);
    this.name = "BartError";
    this.code = code;
  }
}

/** Numbers in rows and columns, kept column by column. */
export class Matrix {
  constructor(data, rows, columns) {
    this.data = data;
    this.rows = rows;
    this.columns = columns;
  }
  get(row, column) {
    return this.data[row + this.rows * column];
  }
  row(i) {
    return Array.from({ length: this.columns }, (_, j) => this.data[i + this.rows * j]);
  }
  column(j) {
    return this.data.subarray(j * this.rows, (j + 1) * this.rows);
  }
  toArrays() {
    return Array.from({ length: this.rows }, (_, i) => this.row(i));
  }
}

const invalid = (message) => new BartError(message, "INVALID");
const snake = (name) => name.replace(/[A-Z]/g, (c) => "_" + c.toLowerCase());
const camel = (name) => name.replace(/_([a-z])/g, (_, c) => c.toUpperCase());
const isMissing = (v) => v === null || v === undefined || (typeof v === "number" && Number.isNaN(v));

// The order of the bytes of UTF-8, which is that of the code points and not that of JavaScript's strings
function byBytes(a, b) {
  const x = Array.from(a), y = Array.from(b);
  for (let i = 0; i < x.length && i < y.length; i++) {
    const d = x[i].codePointAt(0) - y[i].codePointAt(0);
    if (d !== 0) return d;
  }
  return x.length - y.length;
}

// ---- Data: a table is an array with [name, Float64Array] or [name, Int32Array of codes, levels] per column

function column(name, values, isFactor = false) {
  if (values instanceof Float64Array) return [name, values];
  if (ArrayBuffer.isView(values) && !(values instanceof BigInt64Array || values instanceof BigUint64Array || values instanceof DataView)) {
    return [name, Float64Array.from(values)];
  }
  if (!Array.isArray(values)) throw new TypeError(`column "${name}" must be an array`);
  const given = values.filter((v) => !isMissing(v));
  if (given.every((v) => typeof v === "string") && (isFactor || given.length > 0)) {
    const levels = [...new Set(given)].sort(byBytes);
    const code = new Map(levels.map((level, i) => [level, i]));
    return [name, Int32Array.from(values, (v) => (isMissing(v) ? -1 : code.get(v))), levels];
  }
  if (given.every((v) => typeof v === "number" || typeof v === "boolean")) {
    return [name, Float64Array.from(values, (v) => (isMissing(v) ? NaN : Number(v)))];
  }
  throw new TypeError(`column "${name}" must have only numbers (or booleans) or only strings`);
}

// Columns by name, or null for rows of numbers
function named(x) {
  if (Array.isArray(x)) {
    if (x.length === 0 || Array.isArray(x[0]) || ArrayBuffer.isView(x[0])) return null;
    if (x.some((record) => record === null || typeof record !== "object" || Array.isArray(record))) {
      throw new TypeError("the rows of the data must all be arrays or all be objects");
    }
    const names = [...new Set(x.flatMap((record) => Object.keys(record)))];
    return new Map(names.map((name) => [name, x.map((record) => record[name])]));
  }
  if (x instanceof Map) return new Map([...x].map(([name, values]) => [String(name), values]));
  if (x !== null && typeof x === "object") return new Map(Object.entries(x));
  throw new TypeError("the data must be an array of rows, an array of objects or an object of columns");
}

function columnsOfRows(x) {
  if (x instanceof Matrix) return Array.from({ length: x.columns }, (_, j) => Float64Array.from(x.column(j)));
  const width = x.length === 0 ? 0 : x[0].length;
  if (x.some((row) => !(Array.isArray(row) || ArrayBuffer.isView(row)) || row.length !== width)) {
    throw invalid("the rows of the data must be arrays of the same length");
  }
  return Array.from({ length: width }, (_, j) => x.map((row) => row[j]));
}

function checked(table) {
  const rows = table.length === 0 ? 0 : table[0][1].length;
  if (table.some((c) => c[1].length !== rows)) throw invalid("the columns of the data have different lengths");
  return [table, rows];
}

function trainingTable(x) {
  const columns = x instanceof Matrix ? null : named(x);
  if (columns) return checked([...columns].map(([name, values]) => column(name, values)));
  return checked(columnsOfRows(x).map((values, j) => column(`x${j + 1}`, values)));
}

// The columns of a model in new data, by name or, for rows of numbers, by position
function newTable(x, expected) {
  const columns = x instanceof Matrix ? null : named(x);
  if (columns) {
    return checked(expected.map(({ name, levels }) => {
      if (!columns.has(name)) throw invalid(`the data have no column "${name}"`);
      return column(name, columns.get(name), levels !== null);
    }));
  }
  const values = columnsOfRows(x);
  if (values.length !== expected.length && (x instanceof Matrix ? x.rows : x.length) > 0) {
    throw invalid(`the data have ${values.length} columns and the model was built with ${expected.length}`);
  }
  return checked(expected.map(({ name, levels }, j) => column(name, values[j] ?? [], levels !== null)));
}

// All columns of new data, also those the model does not have; null for rows of numbers, which can have no others. An extra column that is neither
// numbers nor strings is passed on by its name only.
function givenTable(x, expected) {
  const columns = x instanceof Matrix ? null : named(x);
  if (!columns) return null;
  const levels = new Map(expected.map((c) => [c.name, c.levels]));
  const known = [...columns].filter(([name]) => levels.has(name)).map(([name, values]) => column(name, values, levels.get(name) !== null));
  const rows = known.length === 0 ? 0 : known[0][1].length;
  const extra = [...columns].filter(([name]) => !levels.has(name)).map(([name, values]) => {
    try {
      const given = column(name, values);
      if (given[1].length === rows) return given;
    } catch {
      // below
    }
    return [name, new Float64Array(rows)];
  });
  return [[...known, ...extra], rows];
}

// What `verbose` shows: R's messages on the console, its warnings as warnings of the console (standard error in Node)
const say = (text) => {
  if (text !== "") console.log(text.replace(/\n$/, ""));
};
const warn = (text) => {
  if (text !== "") console.warn(text);
};

// What the choice among models minimizes, by the engine's numbers. The engine refuses the last two for classes
const LOSS_CODES = ["brier", "log", "misclassification", "rps", "rmse", "log_density"];
const LOSSES = LOSS_CODES.filter((loss) => loss !== "rps");
const ORDINAL_LOSSES = LOSS_CODES.slice(0, 4);
// The searches and the rules of the selection, likewise
const SEARCHES = ["grid", "random", "halving", "bayesopt"];
const RULES = ["local", "globalMax", "globalSe"];

// R's argument type of the functions that count the splits, or the trees that use a feature
const byTrees = (type) => oneOf(type, ["splits", "trees"], "type") === 1;

function oneOf(value, known, name) {
  if (!known.includes(value)) throw invalid(`${name} must be one of ${known.join(", ")}`);
  return known.indexOf(value);
}

// How the posterior draws of a row become its prediction (R's summarize_posterior_via)
function summaryOf(options) {
  const value = options.summarizePosteriorVia ?? "mean";
  oneOf(value, ["mean", "median", "mode"], "summarizePosteriorVia");
  return value;
}

function lossOf(value, known) {
  oneOf(value, known, "lossFunction");
  return LOSS_CODES.indexOf(value);
}

// The folds, given from 0, as the core numbers them, from 1; none: at random
function foldsOf(folds, kFolds) {
  if (folds === undefined || folds === null) return new Int32Array(0);
  if (folds.length === 0) throw invalid("folds is empty");
  return Int32Array.from(folds, (f) => {
    if (!Number.isInteger(f) || f < 0 || f >= kFolds) throw invalid("fold must be 0, ..., kFolds - 1");
    return f + 1;
  });
}

// An integer type of JavaScript: a typed array of integers (R warns that a regression of integers is a regression)
const isWhole = (y) => ArrayBuffer.isView(y) && !(y instanceof Float64Array || y instanceof Float32Array) && y.constructor.name !== "Float16Array";

// The response as numbers and the two classes (null: regression), the second being the one whose probability is predicted
function response(y, classification, positiveClass) {
  const values = ArrayBuffer.isView(y) ? Array.from(y) : y;
  if (!Array.isArray(values)) throw new TypeError("y must be an array");
  if (values.some((v) => v === null || v === undefined)) throw invalid("the response has missing values");
  const numeric = values.every((v) => typeof v === "number");
  classification ??= !numeric || positiveClass !== undefined;
  if (!classification) {
    if (!numeric) throw new TypeError("the response of a regression must be numeric");
    return [Float64Array.from(values), null];
  }
  if (values.some(isMissing)) throw invalid("the response has missing values");
  const classes = [...new Set(values)];
  if (classes.length !== 2) throw invalid(`the response of a classification must have two classes, and has ${classes.length}`);
  classes.sort(numeric ? (a, b) => a - b : (a, b) => byBytes(String(a), String(b)));
  if (positiveClass !== undefined) {
    if (!classes.includes(positiveClass)) throw invalid(`positiveClass is ${String(positiveClass)}, and the classes are ${classes.join(" and ")}`);
    if (classes[0] === positiveClass) classes.reverse();
  }
  return [Float64Array.from(values, (v) => (v === classes[1] ? 1 : 0)), classes];
}

function indexOf(which, names, what = "column") {
  const number = typeof which === "number" ? which : names.indexOf(which);
  if (!Number.isInteger(number) || number < 0 || number >= names.length) throw invalid(`there is no ${what} ${JSON.stringify(which)}`);
  return number;
}

function knownLabels(given, classes) {
  const known = new Set(classes.map(String)), unknown = [...new Set(Array.from(given, String))].filter((label) => !known.has(label));
  if (unknown.length > 0) throw invalid(`newY has levels the model was not trained on: ${unknown.join(", ")}. Drop those rows.`);
}

const CALL_OPTIONS = ["classification", "positiveClass", "numThreads", "signal", "onProgress", "verbose"];

// The options that make a response ordinal, with those of bartMachineOrdinal()
const ORDINAL_OPTIONS = ["levels", "ordinalLink", "linearCovariates", "randomIntercepts"];

const CORE = Symbol("core");
const CHECKED = Symbol("checked");

// The key of what the package uses internally (not part of the API)
export const INTERNAL = Symbol.for("bartmachine.internal");

export function createApi(core, io) {
  const defaults = core.default_options();

  const coreFigure = (kind, a) => {
    try {
      return core.figure(kind, a);
    } catch (e) {
      throw toError(e);
    }
  };
  const guardedCore = (call) => {
    try {
      return call();
    } catch (e) {
      throw toError(e);
    }
  };

  class Figure {
    #parts;
    #columns;
    #height;
    // height: where none is asked for
    constructor(parts, columns = 1, height = 600) {
      this.#parts = parts;
      this.#height = height;
      this.#columns = Math.max(1, Math.min(columns, parts.length));
    }
    get description() {
      return this.#parts.map((part) => JSON.parse(part.json()));
    }
    toJSON() {
      return this.description;
    }
    #size(width, height) {
      const rows = Math.ceil(this.#parts.length / this.#columns);
      return { rows, w: Math.floor(width / this.#columns), h: Math.floor(height / rows) };
    }
    pixels({ width = 800, height = this.#height, scale = 1 } = {}) {
      if (this.#parts.length === 1) return { data: guardedCore(() => this.#parts[0].render(width, height, scale)), width, height };
      const { rows, w, h } = this.#size(width, height);
      const data = new Uint8ClampedArray(w * this.#columns * h * rows * 4).fill(255);
      this.#parts.forEach((part, i) => {
        const pixels = guardedCore(() => part.render(w, h, scale));
        const row = Math.floor(i / this.#columns), column = i % this.#columns;
        for (let line = 0; line < h; line++) {
          data.set(pixels.subarray(line * w * 4, (line + 1) * w * 4), ((row * h + line) * w * this.#columns + column * w) * 4);
        }
      });
      return { data, width: w * this.#columns, height: h * rows };
    }
    png({ width = 800, height = this.#height, scale = 1 } = {}) {
      if (this.#parts.length === 1) return guardedCore(() => this.#parts[0].png(width, height, scale));
      const image = this.pixels({ width, height, scale });
      return guardedCore(() => core.png_of(new Uint8Array(image.data.buffer, image.data.byteOffset, image.data.length), image.width, image.height));
    }
    async save(path, size = {}) {
      await io.write(path, this.png(size));
    }
  }

  const regression = (model, what) => {
    if (model.classification) throw invalid(`${what} is for regression models`);
  };
  const CONVERGENCE = { sigsqs: "sigsq_trace", mh_acceptance: "acceptance", num_nodes: "tree_num_nodes", tree_depths: "tree_depths" }; // R's names
  const INTERVALS = { none: 0, credible: 1, prediction: 2 };

  const plots = {
    PD_QUANTILES: Object.freeze([0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95]),
    plotConvergenceDiagnostics(model, which = Object.keys(CONVERGENCE)) {
      for (const name of which) {
        if (!(name in CONVERGENCE)) throw invalid(`there is no plot ${name}: they are ${Object.keys(CONVERGENCE).join(", ")}`);
      }
      const wanted = which.filter((name) => !(name === "sigsqs" && model.classification));
      if (wanted.length === 0) throw invalid("a classification has no sigma^2 to plot");
      return new Figure(wanted.map((name) => coreFigure(CONVERGENCE[name], { model: model[CORE]() })), wanted.length > 1 ? 2 : 1);
    },
    async plotYVsYhat(model, x, y, options = {}) {
      regression(model, "the plot of y against its fit");
      if (model.ordinal) throw invalid("the plot of y against its fit is for regression models");
      const extended = model instanceof ExtendedModel ? await model.predict(x, { ...options, keepDraws: false }) : null; // everything at once
      const intervals = options.intervals ?? "none";
      if (!(intervals in INTERVALS)) throw invalid('intervals must be "credible" or "prediction"');
      const confLevel = options.confLevel ?? 0.95;
      const empty = new Float64Array(0);
      let lower = empty, upper = empty;
      if (intervals !== "none" && extended) {
        const of = intervals === "credible" ? "" : "prediction_";
        lower = extended[`${of}lower`];
        upper = extended[`${of}upper`];
      } else if (intervals !== "none") {
        const ends = await (intervals === "credible" ? model.calcCredibleIntervals(x, options) : model.calcPredictionIntervals(x, { ...options, numDrawsPerRow: 0 }));
        lower = ends.column(0);
        upper = ends.column(1);
      }
      const yHat = extended ? extended.mean : await model.predict(x, options);
      const a = { y: Float64Array.from(y), y_hat: yHat, lower, upper, intervals: INTERVALS[intervals], conf_level: confLevel, in_sample: options.inSample ?? true };
      return new Figure([coreFigure("y_vs_yhat", a)]);
    },
    sigsqsHistogram(model, options = {}) {
      regression(model, "the histogram of sigma^2");
      return new Figure([coreFigure("sigsq_histogram", { model: model[CORE](), conf_level: options.confLevel ?? 0.95, sigma: options.sigma ?? false })]);
    },
  };

  // The figure of pdPlot() from the averages at the values; of a multiclass model a panel per class
  function dependenceFigure(model, values, averages, feature, confLevel) {
    const a = { values, averages, num_samples: model.numSamples, conf_level: confLevel, feature };
    return new Figure([model instanceof MulticlassModel || model instanceof ExtendedModel ? coreFigure("multiclass_partial_dependence", { ...a, class_labels: model.classes.map(String) })
      : coreFigure("partial_dependence", { ...a, classification: model.classification })]);
  }

  function defaultOptions() {
    return Object.fromEntries(Object.entries(core.default_options()).map(([name, value]) => [camel(name), ArrayBuffer.isView(value) ? Array.from(value) : value]));
  }

  // The options of the engine among `given`, by their names in C; `also`: other names that the function takes
  function engineOptions(given, names, also = []) {
    const out = {};
    for (const [name, value] of Object.entries(given)) {
      const key = snake(name);
      if (CALL_OPTIONS.includes(name) || also.includes(name)) continue;
      if (!(key in defaults) || camel(key) !== name) {
        throw new TypeError(`there is no option ${name}; the options are ${Object.keys(defaults).map(camel).join(", ")}`);
      }
      if (value === null || value === undefined) continue;
      if (key === "mh_prob_steps" || key === "cov_prior_vec") {
        if (typeof value !== "object" || value === null || !(Symbol.iterator in value)) throw invalid(`${name} must be an array of numbers`); // Float64Array.from(1) is an empty array
        out[key] = Float64Array.from(value, Number);
      }
      else if (key === "interaction_constraints") out[key] = Array.from(value, (group) => Int32Array.from(group, (c) => indexOf(c, names)));
      else if (key === "s_sq_y" || key === "response_transform") out[key] = String(value);
      else if (key === "error_prior") {
        if (typeof value !== "object" || Array.isArray(value)) throw new TypeError(`${name} must be an object with the parts of the prior`);
        out[key] = Object.entries(value).filter(([, v]) => isGiven(v)).map(([part, v]) => {
          if (typeof v !== "number") throw new TypeError(`${name}.${part} must be a number`);
          return [snake(part), v];
        });
      }
      else if ((key === "sample_k" || key === "sparse") && typeof value === "boolean") out[key] = value ? 1 : 0;
      else {
        const wanted = typeof defaults[key] === "boolean" ? "boolean" : "number";
        if (typeof value !== wanted) throw new TypeError(`${name} must be a ${wanted}`);
        out[key] = value;
      }
    }
    return out;
  }

  const threads = (options) => options.numThreads ?? io.numThreads();

  function toError(e) {
    const ours = e && typeof e.code === "string" && ["INVALID", "INTERRUPTED", "FAILED"].includes(e.code) && !(e instanceof BartError);
    return ours ? new BartError(e.message, e.code) : e;
  }

  // Runs a job of the core: start(onProgress) gives { promise, stop }
  async function run(options, start) {
    const { signal, onProgress } = options;
    signal?.throwIfAborted();
    let thrown = null;
    // Without threads the work is done before start() returns, and the signal can only be looked at when the engine reports
    const report = onProgress || (signal && core.synchronous)
      ? (share) => {
          if (signal?.aborted) return false;
          try {
            return onProgress?.(share);
          } catch (e) {
            thrown = { error: e };
            return false;
          }
        }
      : null;
    let job;
    try {
      job = start(report);
    } catch (e) {
      throw toError(e);
    }
    const abort = () => job.stop();
    signal?.addEventListener("abort", abort, { once: true });
    try {
      const result = await job.promise;
      signal?.throwIfAborted(); // the work may have been done before the engine looked
      return result;
    } catch (e) {
      if (signal?.aborted && e === signal.reason) throw e;
      if (thrown) throw thrown.error;
      if (e?.code === "INTERRUPTED" && signal?.aborted) throw signal.reason;
      throw toError(e);
    } finally {
      signal?.removeEventListener("abort", abort);
    }
  }

  function problem(x, y, options, also) {
    const [table, rows] = trainingTable(x);
    const [numbers, classes] = response(y, options.classification, options.positiveClass);
    if (numbers.length !== rows) throw invalid(`the data have ${rows} rows and the response ${numbers.length} values`);
    const names = table.map((c) => c[0]);
    const engine = engineOptions(options, names, also);
    // what the messages say of the response: the class whose probability is predicted, and whether a regression has whole numbers
    const target = classes === null ? "1" : String(classes[1]), whole = classes === null && engine.response_transform !== "log" && isWhole(y);
    return { args: [table, numbers, classes !== null, engine, threads(options)], classes, names, rows, engine, target, whole };
  }

  // The table of new data for a model; with verbose, R's warning about features that the training data did not have, which are ignored
  function newData(coreModel, x, columns, options) {
    const table = newTable(x, columns);
    if (options.verbose) {
      const given = givenTable(x, columns);
      if (given !== null) warn(guardedCore(() => coreModel.new_data_warning(...given)));
    }
    return table;
  }

  // With verbose, R's warning about posterior means of a model of log(y) that a few extreme draws rule. r: the results, which then have unreliable_means
  function warnOfUnreliableMeans(r, rows, options) {
    if (options.verbose && "unreliable_means" in r) warn(guardedCore(() => core.unreliable_means_warning(Math.max(...r.unreliable_means), rows)));
  }

  // R's bart_machine_convergence_diagnostics() of a model ({@link BartMachine.bartMachineConvergenceDiagnostics}); its text is R's print()
  // The results of the convergence diagnostics that are indexes: from 1 in the core (as R's), from 0 here
  const CONVERGENCE_INDEXES = ["row", "rows", "chains_f"];

  class ConvergenceDiagnostics {
    #entries;
    #textOf;
    // textOf: for a multiclass model, its own function for the text
    constructor(entries, textOf = core.convergence_text) {
      this.#entries = entries; // as the core gave them, for the text
      this.#textOf = textOf;
      const shifted = entries.map(([name, dim, values]) => [name, dim, CONVERGENCE_INDEXES.includes(name) ? values.map((v) => v - 1) : values]);
      this.results = Object.freeze(results(shifted));
    }
    // R's print() of the diagnostics, line for line (its row numbers are from 1, as R's); maxRowsShown: rows of f(x) named among those flagged
    text(maxRowsShown = 10) {
      if (!Number.isInteger(maxRowsShown) || maxRowsShown < 0) throw invalid("maxRowsShown must be a whole number, at least 0");
      return guardedCore(() => this.#textOf(this.#entries, maxRowsShown));
    }
    toString() {
      return this.text();
    }
    // console.log() in Node shows the text
    [Symbol.for("nodejs.util.inspect.custom")]() {
      return this.text();
    }
    get [Symbol.toStringTag]() {
      return "bartmachine.ConvergenceDiagnostics";
    }
  }

  const wholeNumbers = (values, name) =>
    Int32Array.from(values, (v) => {
      if (!Number.isInteger(v)) throw invalid(`${name} must be whole numbers`);
      return v;
    });

  // The diagnostics of a model of either kind, as the core gives them
  async function diagnose(coreModel, tableOf, x, options) {
    const given = x !== null && x !== undefined;
    const { numRows, rows, rhatThreshold = 1.01, gewekeFrac1 = 0.1, gewekeFrac2 = 0.5, gewekeZThreshold = 1.96 } = options;
    let chosen = new Int32Array(0), count;
    if (rows !== undefined && rows !== null) {
      chosen = wholeNumbers(rows, "rows");
      count = chosen.length;
    } else {
      count = numRows ?? (given ? 50 : 0);
      if (!Number.isInteger(count) || count < 0) throw invalid("numRows must be a whole number, at least 0");
    }
    if (count > 0 && !given) throw invalid("checking f(x) needs the training data x (or numRows: 0)");
    const [table, n] = given ? tableOf(x) : [null, 0];
    if (chosen.some((r) => r < 0 || r >= n)) throw invalid(`the rows must be between 0 and ${n - 1}, the last row of the training data`);
    chosen = chosen.map((r) => r + 1); // the core numbers the rows from 1
    const thresholds = [rhatThreshold, gewekeFrac1, gewekeFrac2, gewekeZThreshold].map(Number);
    return run(options, () => coreModel.convergence_diagnostics(table, n, count, chosen, ...thresholds, threads(options)));
  }

  // ---- The assumptions about the noise, and what R's summary(), tidy() and glance() return

  // The tests by their numbers in the results: R's name, and the structure of the rows that a test of independence needs
  const testNames = core.assumption_tests();
  const TESTS = Array.from({ length: testNames.length / 2 }, (_, code) => ({ test: testNames[2 * code], structure: testNames[2 * code + 1] }));
  const HOMOSKEDASTICITY_TESTS = ["breusch_pagan", "white", "bart"];
  const INDEPENDENCE_TESTS = TESTS.filter((t) => t.structure !== "").map((t) => t.test);
  const given = (value) => value !== undefined && value !== null;

  // The numbers of the tests; none: all of them
  function testCodes(tests, known) {
    if (!given(tests)) return new Int32Array(0);
    const names = typeof tests === "string" ? [tests] : Array.from(tests);
    if (names.length === 0) throw invalid("tests is empty");
    return Int32Array.from(names, (name) => {
      oneOf(name, known, "tests");
      return TESTS.findIndex((t) => t.test === name);
    });
  }

  // The results of a check: a record per test, and the residuals that were tested
  function checkOf(entries, structures = false) {
    const r = results(entries);
    const table = Array.from(r.test, (code, i) => {
      const { test, structure } = TESTS[code];
      return { test, ...(structures && { structure }), statistic: r.statistic[i], ...(r.df && { df: r.df[i] }), p_value: r.p_value[i], n: r.n[i] };
    });
    return { table, residuals: r.residuals, ...(r.fitted && { fitted: r.fitted }) };
  }

  function wholeNumber(options, name, otherwise, least = 1) {
    const value = options[name] ?? otherwise;
    if (!Number.isInteger(value) || value < least) throw invalid(`${name} must be a whole number, at least ${least}`);
    return value;
  }

  function checkOptions(options, names, known, numPermutations) {
    for (const name of Object.keys(options)) {
      if (!["numThreads", "signal", "onProgress", "tests", "numPermutations", "numTrees", "seed", ...names].includes(name)) throw new TypeError(`there is no option ${name}`);
    }
    return {
      tests: testCodes(options.tests, known), seed: options.seed ?? null, num_permutations: wholeNumber(options, "numPermutations", numPermutations),
      num_trees: wholeNumber(options, "numTrees", 20),
    };
  }

  // A number from 0 per row, in the order of the sorted labels
  function groupCodes(groups) {
    const labels = Array.from(groups);
    if (labels.some(isMissing)) throw invalid("groups must not have missing values");
    const numeric = labels.every((v) => typeof v === "number");
    const sorted = [...new Set(labels)].sort(numeric ? (a, b) => a - b : (a, b) => byBytes(String(a), String(b)));
    const code = new Map(sorted.map((label, i) => [label, i]));
    return Int32Array.from(labels, (label) => code.get(label));
  }

  // The numbers of the list that R's summary() returns, single ones as numbers; NaN is R's NA
  function summaryValuesOf(entries, first) {
    return { version: core.engine_version, ...first, ...singles(entries) };
  }
  function singles(entries) {
    if (entries === null) return {};
    return Object.fromEntries(Object.entries(results(entries)).map(([name, v]) => [name, v instanceof Matrix || v.length !== 1 ? v : name === "use_missing_data" ? v[0] !== 0 : v[0]]));
  }

  // The held-out errors of R's summary() with new_data and new_y, as the core gives them, or null without test data. table: () => the core's table; codes(y): the responses
  // as the core takes them
  function heldOut(coreModel, { newData: x, newY, ...options }, table, codes, ...more) {
    if (!given(x) && !given(newY)) return null;
    if (!given(x) || !given(newY)) throw invalid("The held-out error needs both newData and newY.");
    return guardedCore(() => coreModel.held_out_errors(...table(x), codes(newY), threads(options), ...more));
  }
  const withHeldOut = (text, errors) => (errors === null ? text : guardedCore(() => core.summary_with_held_out(text, errors)));
  // 1 for classes[1], the class whose probability is predicted
  const classCodes = (y, classes) => {
    knownLabels(y, classes);
    return Float64Array.from(y, (v) => (String(v) === String(classes[1]) ? 1 : 0));
  };

  // R's glance(), made of these
  function glanceOf(s) {
    const { pred_type, n: nobs, p: num_predictors, num_trees, num_samples, num_chains, rhat = NaN } = s;
    const out = { pred_type, nobs, num_predictors, num_trees, num_samples, num_chains, rhat };
    if ("quantile" in s) {
      return { ...out, sigma: NaN, rmse: NaN, "r.squared": NaN, quantile: s.quantile, check_loss: s.check_loss ?? NaN, "pseudo.r1": s.PseudoR1 ?? NaN };
    }
    const noise = "noise_sd_min" in s ? { noise_sd_min: s.noise_sd_min, noise_sd_median: s.noise_sd_median, noise_sd_max: s.noise_sd_max } : {};
    return pred_type === "regression" ? { ...out, sigma: Math.sqrt(s.sigsq_mean ?? NaN), rmse: s.rmse ?? NaN, "r.squared": s.PseudoRsq ?? NaN, ...noise }
      : { ...out, misclassification_error: s.misclassification_error ?? NaN };
  }

  // How the engine was compiled (R's bart_machine_build_info()); results do not depend on it
  function bartMachineBuildInfo() {
    const pairs = core.build_info().trimEnd().split("\n").map((line) => [line.slice(0, line.indexOf("=")), line.slice(line.indexOf("=") + 1)]);
    return { version: core.engine_version, ...Object.fromEntries(pairs.map(([name, value]) => [name, value === "true" ? true : value === "false" ? false : value])) };
  }

  // Whether predictions are computed on a GPU, for all models of the process (R's set_bart_machine_gpu())
  function setBartMachineGpu(gpu = "auto") {
    core.set_gpu(String(gpu));
  }

  function bartMachineGpuStatus() {
    return core.gpu_status();
  }

  function bartMachineGpuDevices() {
    return core.gpu_devices().split("\n").filter(Boolean).map((line) => {
      const [name, vendor, backend, precision, integrated, memory] = line.split("\t");
      return { name, vendor, backend, precision, integrated: integrated === "true", memory: Number(memory) };
    });
  }

  // ---- The checks of fitted models, which every kind of model has: the engine knows which numbers go with which, and refuses the others with R's words

  // The figures of the checks that have several, in the engine's order
  const CHECK_FIGURES = { check_survival_predictions: ["brier", "riskGroups"], check_causal_assumptions: ["overlap", "balance", "sensitivity"] };

  // What a check gives, in R's names: a table (an array of records), or numbers. entries: as the core gave them, for the text and the figures
  class ModelCheck {
    #entries;
    constructor(entries, what, plot) {
      this.#entries = entries;
      const has = new Map(entries.map(([name, dim, values]) => [name, { dim, values }]));
      const tables = new Map();
      for (const [name, dim, values] of entries) {
        const point = name.indexOf(".");
        if (point < 0) {
          // what only the text and the figures need
          if (["check", "conf_level", "coverage_level", "shown_levels", "features", "treatment", "sd_y", "propensity_source", "estimand"].includes(name)) continue;
          if (name === "title" || name === "threshold") this[name] = values[0];
          else if (name === "calibration_error" || name === "weights" && has.has("features")) {
            const names = has.get(name === "weights" ? "features" : "shown_levels").values;
            this[camel(name)] = Object.fromEntries(names.map((of, i) => [of, values[i]]));
          } else this[camel(name)] = dim.length === 2 && !Array.isArray(values) ? new Matrix(values, dim[0], dim[1]) : values;
          continue;
        }
        const table = name.slice(0, point), column = name.slice(point + 1);
        if (!tables.has(table)) tables.set(table, Array.from(values, () => ({})));
        const of = what === "check_extrapolation" ? { flagged: (v) => (Number.isNaN(v) ? null : v === 1), nearest: (v) => v - 1 }[column] : undefined;
        tables.get(table).forEach((record, i) => {
          record[column] = of ? of(values[i]) : values[i];
        });
      }
      for (const [name, records] of tables) this[camel(name)] = records;
      if (what === "log_predictive_density") return;
      const names = CHECK_FIGURES[what];
      this[names ? "figures" : "figure"] = plot ? this.plot() : null;
    }
    // The figure of the check, or an object with those of a check that has several
    plot() {
      const [[, , [what]]] = this.#entries.filter(([name]) => name === "check");
      const parts = guardedCore(() => core.check_figures(this.#entries))
        .map((part) => new Figure([part], 1, Math.max(600, 230 * JSON.parse(part.json()).panels.length))); // the panels are one above the other
      if (parts.length === 0) throw invalid("logPredictiveDensity() has no plot");
      const names = CHECK_FIGURES[what];
      return names ? Object.fromEntries(names.map((name, i) => [name, parts[i]])) : parts[0];
    }
    // What R prints of it, line for line; digits: 0 for R's default
    text(digits = 0) {
      if (!Number.isInteger(digits) || digits < 0) throw invalid("digits must be a whole number, at least 0");
      return guardedCore(() => core.check_text(this.#entries, digits));
    }
    toString() {
      return this.text();
    }
    // console.log() in Node shows the text
    [Symbol.for("nodejs.util.inspect.custom")]() {
      return this.text();
    }
    get [Symbol.toStringTag]() {
      return "bartmachine.ModelCheck";
    }
  }

  const DATA_OPTIONS = ["newData", "newY", "newExposure"], FOLD_OPTIONS = ["kFolds", "foldsVec", "seed"], CHECK_CALL_OPTIONS = ["numThreads", "signal", "onProgress"];
  const wholeValue = (name, v) => {
    if (!Number.isInteger(v)) throw invalid(`${name} must be a whole number`);
    return v;
  };
  // The options of the checks that are not data, by their names in JavaScript: the name in C, and the value there
  const CHECK_VALUES = {
    foldsVec: ["folds_vec", (v) => wholeNumbers(v, "foldsVec")],
    kFolds: ["k_folds", Number],
    confLevel: ["conf_level", Number],
    seed: ["seed", (v) => wholeValue("seed", v)],
    numBins: ["num_bins", (v) => wholeValue("numBins", v)],
    predictions: ["out_of_fold", (v) => oneOf(v, ["in_sample", "out_of_fold"], "predictions") === 1],
    numDraws: ["num_draws", (v) => wholeValue("numDraws", v)],
    times: ["times", (v) => floats(typeof v === "number" ? [v] : v, "times")],
    numGroups: ["num_groups", (v) => wholeValue("numGroups", v)],
    coverageLevel: ["coverage_level", Number],
    logScale: ["log_scale", Boolean],
    estimand: ["estimand", (v) => oneOf(v, ["ATE", "ATT", "ATC"], "estimand")],
    maxDepth: ["max_depth", (v) => wholeValue("maxDepth", v)],
    minSize: ["min_size", (v) => wholeValue("minSize", v)],
    numSignFlips: ["num_sign_flips", (v) => wholeValue("numSignFlips", v)],
    newExposure: ["new_exposure", (v) => floats(typeof v === "number" ? [v] : v, "newExposure")],
    newYUpper: ["new_y_upper", (v) => floats(v, "newYUpper")],
    newTime: ["new_time", (v) => floats(v, "newTime")],
    newEvent: ["new_event", (v) => wholeNumbers(Array.from(v, Number), "newEvent")],
  };

  // The user's statistics: names of built-in ones, functions, or objects of these, whose keys are the names to show; one or an array of them
  function statisticsOf(given) {
    const entries = [given].flat().flatMap((s) => (s !== null && typeof s === "object" ? Object.entries(s) : [["", s]]));
    for (const [, s] of entries) {
      if (typeof s !== "string" && typeof s !== "function") throw new TypeError("statistics must be names of statistics or functions");
    }
    return {
      statistics: entries.map(([, s]) => (typeof s === "function" ? "" : s)), statistic_names: entries.map(([name]) => name),
      functions: entries.map(([, s]) => s).filter((s) => typeof s === "function"),
    };
  }

  // The values of the user's functions at the responses and at every simulated set, for the engine to finish the check
  function applyStatistics(entries, functions) {
    const r = results(entries), sets = r.replicates.columns;
    const names = r.statistics.filter((_, i) => r.is_function[i] === 1);
    const observed = new Float64Array(functions.length), replicated = new Float64Array(sets * functions.length);
    functions.forEach((f, k) => {
      const value = (y) => {
        const v = f(y);
        if (typeof v !== "number" && typeof v !== "boolean") throw invalid(`The statistic "${names[k]}" must return one number for a vector of responses.`);
        return Number(v);
      };
      observed[k] = value(r.y.slice()); // copies: a function may sort them in place
      for (let s = 0; s < sets; s++) replicated[k * sets + s] = value(r.replicates.column(s).slice());
    });
    return guardedCore(() => core.finish_posterior_predictive(entries, observed, replicated));
  }

  // The base of the classes of models. A class has a method [CHECKED]() with its core, table(x), the core's table of its columns in x, and codes(y), the responses in the engine's numbers.
  class CheckedModel {
    async #check(what, x, options, names, search = null) {
      const { core: coreModel, table, codes } = this[CHECKED]();
      if (options === null || typeof options !== "object") throw new TypeError("the options must be an object");
      for (const name of Object.keys(options)) if (![...CHECK_CALL_OPTIONS, ...names].includes(name)) throw new TypeError(`there is no option ${name}`);
      const o = {};
      for (const [name, value] of Object.entries(options)) {
        if (!given(value) || !(name in CHECK_VALUES)) continue;
        const [key, of] = CHECK_VALUES[name];
        o[key] = of(value);
      }
      if ("seed" in o) o.has_seed = true;
      if (given(options.newData)) [o.new_data, o.new_rows] = table(options.newData);
      if (given(options.newY)) o.new_y = codes(options.newY);
      if (given(options.searchIn)) [o.search_in, o.search_rows] = trainingTable(options.searchIn);
      let functions = [];
      if (given(options.statistics)) ({ functions, statistics: o.statistics, statistic_names: o.statistic_names } = statisticsOf(options.statistics));
      if (given(options.propensity)) {
        if (typeof options.propensity === "string") o.model_propensity = oneOf(options.propensity, ["model"], "propensity") === 0;
        else o.propensity = floats(options.propensity, "propensity");
      }
      const [training, rows] = given(x) ? table(x) : [null, 0];
      const entries = await run(options, (report) => coreModel.check(what, training, rows, threads(options), report, o));
      return new ModelCheck(functions.length > 0 ? applyStatistics(entries, functions) : entries, what, options.plot ?? true);
    }
    // R's check_calibration(); x is the training data, as in the other checks, or null where only newData are predicted
    async checkCalibration(x, options = {}) {
      return this.#check("check_calibration", x, options, [...DATA_OPTIONS, "newYUpper", ...FOLD_OPTIONS, "numBins", "numGroups", "coverageLevel", "confLevel", "plot"]);
    }
    async logPredictiveDensity(x, options = {}) {
      return this.#check("log_predictive_density", x, options, [...DATA_OPTIONS, "newYUpper", ...FOLD_OPTIONS]);
    }
    async checkPosteriorPredictive(x, options = {}) {
      return this.#check("check_posterior_predictive", x, options, ["statistics", "predictions", ...FOLD_OPTIONS, "numDraws", "confLevel", "plot"]);
    }
    async checkSurvivalPredictions(x, options = {}) {
      return this.#check("check_survival_predictions", x, options, ["newData", "newTime", "newEvent", "times", "numGroups", "logScale", ...FOLD_OPTIONS, "confLevel", "plot"]);
    }
    async checkCausalAssumptions(x, options = {}) {
      return this.#check("check_causal_assumptions", x, options, ["estimand", "propensity", ...FOLD_OPTIONS, "confLevel", "plot"]);
    }
    async checkSystematicErrorRegions(x, options = {}) {
      return this.#check("check_systematic_error_regions", x, options, [...DATA_OPTIONS, "searchIn", "maxDepth", "minSize", "numSignFlips", ...FOLD_OPTIONS, "confLevel", "plot"]);
    }
    async checkExtrapolation(x, newData, options = {}) {
      return this.#check("check_extrapolation", x, { ...options, newData }, ["newData", "plot"]);
    }
  }

  // The codes of labels: the position of each among `classes` (of a classification: 1 for classes[1], the class whose probability is predicted); a missing one is NaN
  function levelCodes(y, classes) {
    const position = new Map(classes.map((label, k) => [String(label), k])), labels = Array.from(y);
    const unknown = [...new Set(labels.filter((v) => !isMissing(v)).map(String))].filter((v) => !position.has(v));
    if (unknown.length > 0) throw invalid(`new_y has levels the model was not trained on: ${unknown.join(", ")}.`);
    return Float64Array.from(labels, (v) => (isMissing(v) ? NaN : position.get(String(v))));
  }

  class BartMachine extends CheckedModel {
    #core;
    #info;

    constructor(coreModel, classes = null) {
      super();
      this.#core = coreModel;
      this.#info = coreModel.info();
      if (classes !== null) {
        if (!this.#info.classification) throw invalid("a regression has no classes");
        if (!Array.isArray(classes) || classes.length !== 2 || classes[0] === classes[1]) throw invalid("classes must be two different labels");
        guardedCore(() => coreModel.set_labels([String(classes[1]), String(classes[0])])); // an error if the file has others
      } else if (this.#info.labels.length > 0) {
        classes = [this.#info.labels[1], this.#info.labels[0]];
      }
      this.classes = classes === null ? null : Object.freeze([...classes]);
      this.columns = Object.freeze(this.#info.columns.map(([name, levels]) => Object.freeze({ name, levels })));
      this.features = Object.freeze([...this.#info.features]);
    }
    #alive() {
      if (this.#core === null) throw invalid("the model was freed");
      return this.#core;
    }
    [CHECKED]() {
      return { core: this.#alive(), table: (x) => newTable(x, this.columns), codes: (y) => (this.classification ? levelCodes(y, this.classes ?? [0, 1]) : floats(y, "newY")) };
    }
    get classification() {
      return this.#info.classification;
    }
    get numTrees() {
      return this.#info.num_trees;
    }
    get numSamples() {
      return this.#info.num_samples;
    }
    getSigsqs() {
      return this.#alive().sigsqs();
    }
    getVarCountsOverChain({ type = "splits" } = {}) {
      return new Matrix(this.#alive().inclusion_counts(byTrees(type)), this.numSamples, this.features.length);
    }
    #byFeature(values) {
      return Object.fromEntries(this.features.map((name, j) => [name, values[j]]));
    }
    getVarPropsOverChain({ type = "splits" } = {}) {
      return this.#byFeature(this.#alive().inclusion_shares(byTrees(type)));
    }
    // the draws of the sparse prior, which only the program that built the model has
    #ofSparsePrior(values) {
      if (values.length === 0) {
        throw invalid("the model has no split probabilities: it was built with sparse: false, or loaded from a file, which does not keep them");
      }
      return values;
    }
    splitProbabilities() {
      return this.#byFeature(this.#ofSparsePrior(this.#alive().split_probabilities()));
    }
    splitConcentrations() {
      const draws = this.#ofSparsePrior(this.#alive().split_concentrations());
      const chains = this.#alive().record().num_chains;
      return new Matrix(draws, draws.length / chains, chains);
    }
    interactionCounts() {
      return new Matrix(this.#alive().interaction_counts(), this.features.length, this.features.length);
    }
    convergence() {
      const [rhat, essBulk, essTail] = this.#alive().convergence();
      return { rhat, essBulk, essTail };
    }
    // The promise of what a method of the core gives at the rows of x, and their number
    #predictions(method, x, options, ...more) {
      const coreModel = this.#alive();
      const [table, rows] = newData(coreModel, x, this.columns, options);
      return [run(options, () => coreModel[method](table, rows, threads(options), ...more)), rows];
    }
    async predict(x, options = {}) {
      return this.#predictions("predict", x, options, summaryOf(options))[0];
    }
    async predictClass(x, options = {}) {
      if (!this.classification) throw invalid("the model is a regression");
      if (this.classes === null) throw invalid("the file of the model has no labels of its classes: give them to bartMachineLoad() or fromBytes()");
      const probRuleClass = options.probRuleClass ?? 0.5;
      return Array.from(await this.predict(x, options), (p) => this.classes[p > probRuleClass ? 1 : 0]);
    }
    async bartMachineGetPosterior(x, options = {}) {
      const [draws, rows] = this.#predictions("posterior", x, options);
      return new Matrix(await draws, rows, this.numSamples);
    }
    async calcCredibleIntervals(x, options = {}) {
      const [ends, rows] = this.#predictions("credible_intervals", x, options, options.confLevel ?? 0.95);
      return new Matrix(await ends, rows, 2);
    }
    async calcPredictionIntervals(x, options = {}) {
      const [ends, rows] = this.#predictions("prediction_intervals", x, options, options.confLevel ?? 0.95, options.numDrawsPerRow ?? 0);
      return new Matrix(await ends, rows, 2);
    }
    // R's pd_plot(): the average prediction over the rows of x if feature j had each of the values in all of them (values x draws), and the plot
    async pdPlot(x, j, values, options = {}) {
      const at = Float64Array.from(values, Number), number = indexOf(j, this.features, "feature");
      const [draws] = this.#predictions("partial_dependence", x, options, number, at);
      const averages = new Matrix(await draws, at.length, this.numSamples);
      const figure = options.plot ?? true ? dependenceFigure(this, at, averages.data, this.features[number], options.confLevel ?? 0.95) : null;
      return { values: at, averages, figure };
    }
    // R's bart_predict_for_test_data(): the predictions for data whose response is known, and their errors
    async bartPredictForTestData(newData, newY, options = {}) {
      const predicted = await this.predict(newData, options);
      if (!this.classification) {
        const y = floats(newY, "newY");
        return { yHat: predicted, ...regressionErrors(y, predicted), e: y.map((v, i) => v - predicted[i]) };
      }
      const classes = this.classes ?? [0, 1], probRuleClass = options.probRuleClass ?? 0.5;
      knownLabels(newY, classes);
      const actual = Array.from(newY, (v) => String(v) === String(classes[1]));
      return { yHat: Array.from(predicted, (p) => classes[p > probRuleClass ? 1 : 0]), pHat: predicted, ...classificationErrors(actual, predicted, { probRuleClass }) };
    }
    treeDepths() {
      return new Matrix(this.#alive().tree_shapes()[0], this.numSamples, this.numTrees);
    }
    treeNumNodes() {
      return new Matrix(this.#alive().tree_shapes()[1], this.numSamples, this.numTrees);
    }
    samplerRecord() {
      const r = this.#alive().record();
      const rows = r.num_iterations + 1;
      return {
        numIterations: r.num_iterations,
        numChains: r.num_chains,
        numBurnIn: r.num_burn_in,
        thin: r.thin,
        sigsqs: r.sigsqs.length > 0 ? new Matrix(r.sigsqs, rows, r.num_chains) : null,
        acceptance: r.acceptance.length > 0 ? new Matrix(r.acceptance, rows, r.num_chains) : null,
      };
    }
    // R's bart_machine_convergence_diagnostics(), with R's defaults. x: the training data, needed to check f(x) at its rows (a model does not keep
    // them); numRows evenly spaced rows of them (50; 0 without x) or the rows numbered from 0 (as in the results; the text numbers them from 1, as R's)
    async bartMachineConvergenceDiagnostics(x = null, options = {}) {
      return new ConvergenceDiagnostics(await diagnose(this.#alive(), (data) => newTable(data, this.columns), x, options));
    }
    // The leaf of every row of x in every tree, by its position in the tree (the node of extractRawNodeData, from 0 at the root): rows x numSamples x numTrees
    async leaves(x, options = {}) {
      const coreModel = this.#alive();
      const [table, rows] = newTable(x, this.columns);
      const data = await run(options, () => coreModel.leaves(table, rows));
      return { data, dims: [rows, this.numSamples, this.numTrees] };
    }
    // the training data and new data (null: the training data) as the core takes them
    #trainingAndNew(xTrain, xNew) {
      const [training, n] = newTable(xTrain, this.columns);
      const [other, m] = xNew === null || xNew === undefined ? [null, 0] : newTable(xNew, this.columns);
      return [training, n, other, other === null ? n : m];
    }
    // R's node_prediction_training_data_indices(): 1 where a row of xNew (by default the training data) and a training row reach the same leaf of a
    // tree, new rows x numSamples x numTrees x training rows. xTrain must be the data the model was fitted to, which a model does not keep.
    async nodePredictionTrainingDataIndices(xTrain, xNew = null, options = {}) {
      const coreModel = this.#alive();
      const [training, n, other, m] = this.#trainingAndNew(xTrain, xNew);
      const data = await run(options, () => coreModel.same_leaf(training, n, other, other === null ? 0 : m));
      return { data, dims: [m, this.numSamples, this.numTrees, n] };
    }
    // R's get_projection_weights(): the weight of every training row in the prediction at every row of xNew (by default the training data), new rows x
    // training rows. xTrain must be the data the model was fitted to. regressionKludge (with yTrain, their response): R's regression_kludge, times the
    // slope of the least-squares line of the predictions at xNew on the averages of yTrain with these weights.
    async getProjectionWeights(xTrain, xNew = null, options = {}) {
      const coreModel = this.#alive();
      const [training, n, other, m] = this.#trainingAndNew(xTrain, xNew);
      let y = null;
      if (options.regressionKludge) {
        if (options.yTrain === undefined || options.yTrain === null) throw invalid("regressionKludge needs yTrain, the response the model was fitted to");
        y = vector("yTrain", options.yTrain, n);
      }
      const data = await run(options, () => coreModel.projection_weights(training, n, other, other === null ? 0 : m, threads(options), y));
      return new Matrix(data, m, n);
    }
    // R's extract_raw_node_data() of posterior sample `g` (from 0; R's is from 1): a column per name, a row per node. With xTrain, the data the model was fitted
    // to, also the numbers of records and the posterior moments of the leaves (the mean needs keepLeafYAvg).
    async extractRawNodeData(g = 0, xTrain = null, options = {}) {
      const coreModel = this.#alive();
      if (!Number.isInteger(g)) throw invalid("g must be a whole number, from 0");
      const [training, n] = xTrain === null || xTrain === undefined ? [null, 0] : newTable(xTrain, this.columns);
      return run(options, () => coreModel.node_table(training, n, g));
    }
    // for the figures: the model of the core
    [CORE]() {
      return this.#alive();
    }
    toBytes(options = {}) {
      const version = options.version ?? 0; // 0: that which holds all of the model
      return guardedCore(() => this.#alive().serialize(version));
    }
    async bartMachineSave(path, options = {}) {
      await io.write(path, this.toBytes(options));
    }
    free() {
      const coreModel = this.#core;
      this.#core = null;
      coreModel?.free();
    }
    get [Symbol.toStringTag]() {
      const kind = this.classification ? "classification" : "regression";
      return `bartmachine.BartMachine: ${kind}, ${this.numTrees} trees, ${this.numSamples} draws, ${this.features.length} features`;
    }
    // R's summary() (and print()) of the model, line for line. labels: for classification, the names of the class whose probability is predicted
    // and of the other (R's levels coded 1 and 0); by default `classes` (second, then first), or "1" and "0" for a model without them.
    // probRuleClass: the class is predicted where its probability is above it, for the confusion matrix (R's prob_rule_class).
    // newData, newY: test data, for the held-out errors
    summary({ labels = null, probRuleClass = 0.5, ...test } = {}) {
      let names = [];
      if (labels !== null && labels !== undefined) {
        names = Array.from(labels, String);
        if (names.length !== 2) throw invalid("labels must be the names of the two classes: that whose probability is predicted, then the other");
      } else if (this.classification && this.classes !== null) {
        names = [String(this.classes[1]), String(this.classes[0])];
      }
      const errors = this.#heldOut(test, probRuleClass);
      return withHeldOut(guardedCore(() => this.#alive().summary(names, Number(probRuleClass))), errors);
    }
    #heldOut(test, probRuleClass) {
      const codes = (y) => (this.classification ? classCodes(y, this.classes ?? [0, 1]) : floats(y, "newY"));
      return heldOut(this.#alive(), test, (x) => newTable(x, this.columns), codes, Number(probRuleClass));
    }
    // the number of rows of the training data; 0 for a loaded model
    get numRows() {
      return this.#alive().num_rows();
    }
    // The numbers of summary(), unrounded, by the names of the list that R's summary() returns
    summaryValues({ probRuleClass = 0.5, ...test } = {}) {
      const first = { pred_type: this.classification ? "classification" : "regression", rhat_of: "f(x)" };
      const errors = this.#heldOut(test, probRuleClass);
      return { ...summaryValuesOf(guardedCore(() => this.#alive().summary_values(Number(probRuleClass))), first), ...singles(errors) };
    }
    // R's tidy(): a record per feature, the most used first; type: "splits", or "trees" to count the trees that use the feature
    tidy({ type = "splits" } = {}) {
      const shares = this.#alive().inclusion_shares(byTrees(type)), counts = this.getVarCountsOverChain({ type });
      const rows = this.features.map((term, j) => ({ term, inclusion_proportion: shares[j], count: counts.column(j).reduce((sum, c) => sum + c, 0) }));
      return rows.sort((a, b) => b.inclusion_proportion - a.inclusion_proportion); // stable: ties in the order of the features
    }
    // R's glance()
    glance() {
      return glanceOf(this.summaryValues());
    }
    // R's check_assumption_homoskedasticity(): x is the training data
    async checkAssumptionHomoskedasticity(x, options = {}) {
      const { residuals = "in_sample" } = options;
      const folds = oneOf(residuals, ["in_sample", "out_of_fold"], "residuals") === 1 ? wholeNumber(options, "kFolds", 5, 2) : 0;
      const o = { ...checkOptions(options, ["residuals", "kFolds", "heteroPlot", "plot"], HOMOSKEDASTICITY_TESTS, 50), num_folds: folds };
      const againstFitted = oneOf(options.heteroPlot ?? "yhats", ["yhats", "ys"], "heteroPlot") === 0;
      const coreModel = this.#alive(), [table, rows] = newTable(x, this.columns);
      const check = checkOf(await run(options, (report) => coreModel.check_homoskedasticity(table, rows, threads(options), report, o)));
      check.figure = null;
      if (options.plot ?? true) {
        // the residuals that were tested, against their fitted values (out of fold if they are) or the response
        const { fitted, residuals: tested } = check;
        const at = againstFitted ? fitted : fitted.map((v, i) => v + tested[i]);
        check.figure = new Figure([coreFigure("residuals_vs", { x: at, residuals: tested, x_is_fitted: againstFitted })]);
      }
      return check;
    }
    // R's check_assumption_independence(), along the structures that are given
    async checkAssumptionIndependence(options = {}) {
      const { order, groups, coordinates } = options;
      const o = checkOptions(options, ["order", "groups", "coordinates", "maxLag", "kNeighbors", "bartPermutations"], INDEPENDENCE_TESTS, 199);
      const at = !given(coordinates) ? [] : coordinates instanceof Matrix ? coordinates.toArrays() : Array.from(coordinates, (row) => (typeof row === "number" ? [row] : Array.from(row)));
      for (const [name, values] of [["order", order], ["groups", groups], ["coordinates", given(coordinates) ? at : null]]) {
        if (given(values) && this.numRows > 0 && values.length !== this.numRows) {
          throw invalid(`${name} must have a value for each of the ${this.numRows} training rows; it has ${values.length}`);
        }
      }
      const width = at.length === 0 ? 0 : at[0].length;
      if (at.some((row) => row.length !== width)) throw invalid("the rows of coordinates have different lengths");
      const flat = Float64Array.from({ length: width * at.length }, (_, i) => at[i % at.length][Math.floor(i / at.length)] ?? NaN);
      Object.assign(o, {
        order: given(order) ? vector("order", order, order.length) : new Float64Array(0), group: given(groups) ? groupCodes(groups) : new Int32Array(0),
        coordinates: flat, num_coordinates: width, max_lag: given(options.maxLag) ? wholeNumber(options, "maxLag") : 0,
        k_neighbors: wholeNumber(options, "kNeighbors", 8), bart_permutations: wholeNumber(options, "bartPermutations", 39),
      });
      const coreModel = this.#alive();
      return checkOf(await run(options, (report) => coreModel.check_independence(threads(options), report, o)), true);
    }
    // The tests of R's check_assumption_error_normality()
    checkAssumptionErrorNormality({ plot = true } = {}) {
      const check = checkOf(guardedCore(() => this.#alive().check_error_normality()));
      return { ...check, figure: plot ? new Figure([coreFigure("residuals_qq", { residuals: check.residuals })]) : null };
    }
  }

  // ---- The models built on the existing fits: causal effects, survival and competing risks, recurrent events, hurdle models, counts

  const KINDS = { causal: 10, survival: 11, competing_risks: 12, recurrent: 13, hurdle: 14, count: 15 };
  const COUNT_FAMILIES = ["poisson", "negative_binomial"];
  const wrapperDefaults = core.default_wrapper_options();
  // The options that the fits of these models take besides those of bartMachine(), by their names in JavaScript and in C
  const WRAPPER_OPTIONS = {
    binary: "binary", overlapCut: "overlap_cut", excludeFlagged: "exclude_flagged", eventLevel: "event_level", confLevel: "conf_level",
    addedWeights: "added_weights", numTimePoints: "num_time_points", logTransform: "log_transform", priorSd: "prior_sd", sparseCovariatesOnly: "sparse_covariates_only",
  };

  // Results of the core, [name, dimensions, numbers] each, as an object: a Float64Array for a vector, a Matrix for a matrix.
  // record_time, the position in the grid of a person-time record, is from 1 in the core (as the C interface's), from 0 here.
  function results(entries) {
    return Object.fromEntries(entries.map(([name, dim, values]) => [name, dim.length === 2 ? new Matrix(values, dim[0], dim[1])
      : name === "record_time" ? values.map((v) => v - 1) : values]));
  }

  function vector(name, values, rows) {
    const out = Float64Array.from(values ?? [], (v) => (typeof v === "number" ? v : NaN));
    if (out.length !== rows) throw invalid(`${name} must have a value per row of the data (${rows})`);
    if (out.some(Number.isNaN)) throw invalid(`${name} must be numbers without missing values`);
    return out;
  }

  function histories(eventTimes, endTime, rows) {
    if (!Array.isArray(eventTimes) || eventTimes.length !== rows) throw invalid(`eventTimes must have an array of times per row of the data (${rows})`);
    const offsets = new Int32Array(rows + 1);
    eventTimes.forEach((times, i) => {
      offsets[i + 1] = offsets[i] + Array.from(times).length;
    });
    const flat = Float64Array.from(eventTimes.flatMap((times) => Array.from(times, Number)));
    if (flat.some(Number.isNaN)) throw invalid("eventTimes must be numbers");
    return [offsets, flat, vector("endTime", endTime, rows)];
  }

  // The covariates and options of a fit; `own`: the names of the options of this kind
  // added: the columns the model adds after the covariates, which interactionConstraints may name (or number, after the covariates; a name that a covariate has too is
  // the covariate)
  function wrapperProblem(x, options, own, added = []) {
    const [table, rows] = trainingTable(x);
    const names = table.map((c) => c[0]);
    const special = ["propensity", "overlapRule", "family", "exposure", "dispersionPrior"];
    const engine = engineOptions(options, [...names, ...added], [...Object.keys(WRAPPER_OPTIONS), ...special, "wait"]);
    const wrapper = {};
    for (const [name, key] of Object.entries(WRAPPER_OPTIONS)) {
      const value = options[name];
      if (value === null || value === undefined) continue;
      if (!own.includes(name)) throw new TypeError(`${name} is not an option of this model`);
      if (key === "added_weights") wrapper[key] = Float64Array.from(value, Number);
      else if (key === "event_level") wrapper[key] = String(value);
      else {
        const wanted = typeof wrapperDefaults[key] === "boolean" ? "boolean" : "number";
        if (typeof value !== wanted) throw new TypeError(`${name} must be a ${wanted}`);
        wrapper[key] = value;
      }
    }
    for (const name of special) {
      if (options[name] !== undefined && options[name] !== null && !own.includes(name)) throw new TypeError(`${name} is not an option of this model`);
    }
    return { table, rows, engine, wrapper, threads: threads(options) };
  }

  class WrapperModel extends CheckedModel {
    #core;
    #info;
    constructor(coreModel) {
      super();
      this.#core = coreModel;
      this.#info = coreModel.info();
      const allowed = this.constructor.kinds;
      if (allowed && !allowed.includes(this.#info.kind_name)) {
        coreModel.free();
        throw invalid(`the model is a ${this.#info.kind_name} model, not a ${allowed.join(" or ")} model`);
      }
      this.columns = Object.freeze(this.#info.columns.map(([name, levels]) => Object.freeze({ name, levels })));
      this.features = Object.freeze([...this.#info.features]);
      this.roles = Object.freeze([...this.#info.roles]);
    }
    /** A model of this class from its bytes (or a file of R's bart_machine_save()); another kind is refused. */
    static fromBytes(bytes) {
      if (!(bytes instanceof Uint8Array)) throw new TypeError("the bytes of a model must be a Uint8Array (or a Buffer)");
      return new this(guardedCore(() => core.deserialize_wrapper(bytes)));
    }
    #alive() {
      if (this.#core === null) throw invalid("the model was freed");
      return this.#core;
    }
    [CHECKED]() {
      return { core: this.#alive(), table: (x) => newTable(x, this.columns), codes: (y) => floats(y, "newY") };
    }
    get kind() {
      return this.#info.kind_name;
    }
    get useMissingData() {
      return this.#info.use_missing_data;
    }
    get numSamples() {
      return this.#info.num_samples;
    }
    get numTrees() {
      return Object.fromEntries(this.roles.map((role, i) => [role, this.#info.num_trees[i]]));
    }
    get confLevel() {
      return this.summaryValues().conf_level[0];
    }
    summaryValues() {
      return results(this.#alive().summary());
    }
    // The text that R prints, line for line
    summary() {
      return guardedCore(() => this.#alive().summary_text());
    }
    fitResults() {
      return results(this.#alive().fit_results());
    }
    toBytes() {
      return this.#alive().serialize();
    }
    async bartMachineSave(path) {
      await io.write(path, this.toBytes());
    }
    free() {
      const coreModel = this.#core;
      this.#core = null;
      coreModel?.free();
    }
    get [Symbol.toStringTag]() {
      return `bartmachine.${this.constructor.name}: ${this.kind}, forests ${this.roles.join(", ")}, ${this.numSamples} draws, ${this.features.length} features`;
    }
    // (internal) The results of a method of the core at the rows of tables, each [table, rows]
    async _results(method, options, tables, ...more) {
      const coreModel = this.#alive();
      return results(await run(options, () => coreModel[method](...tables.flat(), threads(options), ...more)));
    }
    // (internal)
    _table(x, options) {
      return newData(this.#alive(), x, this.columns, options);
    }
    _confLevel(options) {
      return options.confLevel ?? this.confLevel;
    }
  }

  // R's tidy() and augment() of the effects of a causal model or a causal forest
  function tidyEffects(s, confLevel) {
    // of a causal forest ate_draws has the units left out as flagged too
    const draws = [s.averaged_ate_draws ?? s.ate_draws, s.att_draws, s.atc_draws], size = draws[0].length;
    const flat = Float64Array.from({ length: 3 * size }, (_, i) => draws[i % 3][Math.floor(i / 3)]);
    const e = guardedCore(() => core.summarize_draws(flat, 3, size, confLevel));
    return ["ATE", "ATT", "ATC"].map((term, i) => ({ term, estimate: e[i], "std.error": e[3 + i], "conf.low": e[6 + i], "conf.high": e[9 + i], n: s.num_averaged[i] }));
  }
  function augmentEffects(r, x, treatment) {
    if (!("cate_mean" in r)) throw invalid("a loaded model has no results at the training data: use predict()");
    const rows = r.cate_mean.length, z = vector("treatment", treatment, rows);
    const columns = (x instanceof Matrix ? null : named(x)) ?? new Map(columnsOfRows(x).map((values, j) => [`x${j + 1}`, values]));
    if ([...columns.values()].some((values) => values.length !== rows)) throw invalid(`the model was fitted to ${rows} rows, and x has others`);
    return Array.from(z, (treated, i) => ({
      ...Object.fromEntries([...columns].map(([name, values]) => [name, values[i]])), ".treatment": treated, ".fitted": (treated === 1 ? r.mu_1 : r.mu_0)[i],
      ".mu_0": r.mu_0[i], ".mu_1": r.mu_1[i], ".cate": r.cate_mean[i], ".cate_sd": r.cate_sd[i], ".cate_lower": r.cate_lower[i], ".cate_upper": r.cate_upper[i],
      ".flagged": r.flagged[i] === 1,
    }));
  }

  class CausalModel extends WrapperModel {
    static kinds = ["causal"];
    /** R's $estimates: estimand (ATE, ATT, ATC), estimate, sd, lower, upper, n */
    estimates() {
      const s = this.summaryValues();
      const e = s.estimates;
      return { estimand: ["ATE", "ATT", "ATC"], estimate: e.column(0), sd: e.column(1), lower: e.column(2), upper: e.column(3), n: s.num_averaged };
    }
    // R's tidy(): the estimates under the names of broom, a record each, with intervals of any level (by default that of the model)
    tidy(options = {}) {
      return tidyEffects(this.summaryValues(), this._confLevel(options));
    }
    // R's augment(): the training data, which the model does not keep, with its results: a record per row
    augment(x, treatment) {
      return augmentEffects(this.fitResults(), x, treatment);
    }
    async predict(x, options = {}) {
      const [table, rows] = this._table(x, options);
      const scores = isGiven(options.newPropensity) ? vector("newPropensity", options.newPropensity, rows) : null;
      return this._results("causal_effects", options, [[table, rows]], scores, this._confLevel(options));
    }
  }

  class SurvivalModel extends WrapperModel {
    static kinds = ["survival", "competing_risks"];
    get times() {
      return this.summaryValues().times;
    }
    get numEvents() {
      return this.roles.length;
    }
    async predict(x, options = {}) {
      const [table, rows] = this._table(x, options);
      return this._results("event_curves", options, [[table, rows]], options.rmstHorizon ?? NaN, this._confLevel(options));
    }
    async bartMachineHazardRatio(newData1, newData0, options = {}) {
      const one = this._table(newData1, options), zero = this._table(newData0, options);
      const event = options.event ?? 1;
      if (!Number.isInteger(event)) throw invalid("event must be an integer");
      return this._results("hazard_ratio", options, [one, zero], event, this._confLevel(options));
    }
  }

  class RecurrentModel extends WrapperModel {
    static kinds = ["recurrent"];
    get times() {
      return this.summaryValues().times;
    }
    async predict(x, eventTimes, endTime, options = {}) {
      const [table, rows] = this._table(x, options);
      return this._results("recurrent", options, [[table, rows]], ...histories(eventTimes, endTime, rows), this._confLevel(options));
    }
  }

  class HurdleModel extends WrapperModel {
    static kinds = ["hurdle"];
    async predict(x, options = {}) {
      const [table, rows] = this._table(x, options);
      const seed = options.seed ?? null;
      if (seed !== null && !Number.isInteger(seed)) throw invalid("seed must be an integer");
      return this._results("hurdle", options, [[table, rows]], this._confLevel(options), seed, options.keepDraws ?? false);
    }
  }

  // a number per row, or one for all of them
  const exposures = (exposure, rows) => (exposure === null || exposure === undefined ? null
    : vector("exposure", typeof exposure === "number" ? new Float64Array(rows).fill(exposure) : exposure, rows));

  class CountModel extends WrapperModel {
    static kinds = ["count"];
    get family() {
      return COUNT_FAMILIES[this.summaryValues().negative_binomial[0]];
    }
    async predict(x, options = {}) {
      const [table, rows] = this._table(x, options);
      return this._results("count", options, [[table, rows]], exposures(options.exposure, rows), this._confLevel(options), options.keepDraws ?? false);
    }
  }

  // What makes a model of the core that was just fitted one of the class `Kind`. The warning is R's, of covariates with the name of a column that the model adds
  const fittedAs = (Kind) => (coreModel) => {
    const model = new Kind(coreModel);
    warn(guardedCore(() => coreModel.fit_warning()));
    return model;
  };

  const WRAPPER_CLASSES = { causal: CausalModel, survival: SurvivalModel, competing_risks: SurvivalModel, recurrent: RecurrentModel, hurdle: HurdleModel, count: CountModel };

  async function bartMachineCausal(x, treatment, y, options = {}) {
    waits(options);
    const p = wrapperProblem(x, options, ["binary", "propensity", "overlapRule", "overlapCut", "excludeFlagged", "eventLevel", "confLevel", "addedWeights", "sparseCovariatesOnly"],
      options.propensity === false ? ["treatment"] : ["treatment", "propensity_score"]);
    const { propensity, overlapRule } = options;
    if (overlapRule !== undefined && overlapRule !== null) {
      if (!["sd", "chisq"].includes(overlapRule)) throw invalid('overlapRule must be "sd" or "chisq"');
      p.wrapper.overlap_chisq = overlapRule === "chisq";
    }
    if (typeof propensity === "boolean") p.wrapper.propensity = propensity ? 1 : 0;
    else if (propensity !== undefined && propensity !== null) {
      p.wrapper.propensity = 2;
      p.wrapper.propensity_scores = vector("propensity", propensity, p.rows);
    }
    const z = vector("treatment", treatment, p.rows), response = vector("y", y, p.rows);
    const args = [p.table, p.rows, z, response, p.engine, p.wrapper, p.threads];
    return fitOrStart(options, (report) => core.fit_causal(...args, report), () => core.start_causal(...args), fittedAs(CausalModel));
  }

  async function fitEvents(x, time, event, options, competing) {
    waits(options);
    const p = wrapperProblem(x, options, ["numTimePoints", "confLevel", "addedWeights"], ["time"]);
    const codes = Array.from(event ?? []);
    if (codes.length !== p.rows) throw invalid(`event must have a value per row of the data (${p.rows})`);
    if (!codes.every(Number.isInteger)) throw new TypeError("event must be whole numbers: 0 for censored, else the type of event");
    if (!competing && !codes.every((c) => c === 0 || c === 1)) throw invalid("event must be 0 (censored) or 1: for more types of event, use bartMachineCompetingRisks");
    if (competing && Math.max(0, ...codes) < 2) throw invalid("competing risks need at least two types of event (codes 1 and 2): for one, use bartMachineSurvival");
    const t = vector("time", time, p.rows);
    const args = [p.table, p.rows, t, Int32Array.from(codes), p.engine, p.wrapper, p.threads];
    return fitOrStart(options, (report) => core.fit_events(...args, report), () => core.start_events(...args), fittedAs(SurvivalModel));
  }

  const bartMachineSurvival = (x, time, event, options = {}) => fitEvents(x, time, event, options, false);
  const bartMachineCompetingRisks = (x, time, event, options = {}) => fitEvents(x, time, event, options, true);

  async function bartMachineRecurrent(x, eventTimes, endTime, options = {}) {
    waits(options);
    const p = wrapperProblem(x, options, ["numTimePoints", "confLevel", "addedWeights"], ["time", "num_previous", "time_since"]);
    const h = histories(eventTimes, endTime, p.rows);
    const args = [p.table, p.rows, ...h, p.engine, p.wrapper, p.threads];
    return fitOrStart(options, (report) => core.fit_recurrent(...args, report), () => core.start_recurrent(...args), fittedAs(RecurrentModel));
  }

  async function bartMachineHurdle(x, y, options = {}) {
    waits(options);
    const p = wrapperProblem(x, options, ["logTransform", "confLevel"]);
    const response = vector("y", y, p.rows);
    const args = [p.table, p.rows, response, p.engine, p.wrapper, p.threads];
    return fitOrStart(options, (report) => core.fit_hurdle(...args, report), () => core.start_hurdle(...args), (model) => new HurdleModel(model));
  }

  async function bartMachineCount(x, y, options = {}) {
    waits(options);
    const p = wrapperProblem(x, options, ["family", "exposure", "priorSd", "dispersionPrior", "confLevel"]);
    const family = options.family ?? "poisson";
    if (!COUNT_FAMILIES.includes(family)) throw invalid('family must be "poisson" or "negative_binomial"');
    p.wrapper.negative_binomial = family === "negative_binomial";
    if (options.exposure !== null && options.exposure !== undefined) p.wrapper.exposure = vector("exposure", options.exposure, p.rows);
    if (p.wrapper.prior_sd !== undefined && !(p.wrapper.prior_sd > 0)) throw invalid("priorSd must be a positive number");
    if (options.dispersionPrior !== null && options.dispersionPrior !== undefined) {
      [p.wrapper.dispersion_prior_a, p.wrapper.dispersion_prior_b] = vector("dispersionPrior (two positive numbers)", options.dispersionPrior, 2);
    }
    const response = vector("y", y, p.rows);
    const args = [p.table, p.rows, response, p.engine, p.wrapper, p.threads];
    return fitOrStart(options, (report) => core.fit_count(...args, report), () => core.start_count(...args), (model) => new CountModel(model));
  }

  // ---- Classification with three or more classes

  const METHODS = ["sequential", "probit_independent", "probit", "logit"];
  const MULTICLASS_OPTIONS = { multiclassMethod: "method", classOrder: "class_order", referenceClass: "reference_class", gammaVariance: "gamma_variance", phiDf: "phi_df", phiScale: "phi_scale", numMc: "num_mc" };

  // The sorted classes of y (numbers by value, strings by their bytes), or null if y is not classes of three or more
  function multiclassLabels(y, classification, positiveClass) {
    if (classification === false || positiveClass !== undefined) return null;
    const values = ArrayBuffer.isView(y) ? Array.from(y) : y;
    if (!Array.isArray(values) || values.some(isMissing)) return null;
    const numeric = values.every((v) => typeof v === "number");
    if (numeric && !classification) return null;
    const labels = [...new Set(values)];
    if (labels.length < 3) return null;
    return labels.sort(numeric ? (a, b) => a - b : (a, b) => byBytes(String(a), String(b)));
  }

  class MulticlassModel extends CheckedModel {
    #core;
    #info;
    constructor(coreModel, labels = null) {
      super();
      this.#core = coreModel;
      this.#info = coreModel.info();
      /** The labels of the classes, in the order of the columns of the probabilities */
      this.classes = Object.freeze(labels === null ? [...this.#info.class_labels] : [...labels]);
      this.columns = Object.freeze(this.#info.columns.map(([name, levels]) => Object.freeze({ name, levels })));
      this.features = Object.freeze([...this.#info.features]);
    }
    static fromBytes(bytes) {
      if (!(bytes instanceof Uint8Array)) throw new TypeError("the bytes of a model must be a Uint8Array (or a Buffer)");
      return new MulticlassModel(guardedCore(() => core.deserialize_multiclass(bytes)));
    }
    #alive() {
      if (this.#core === null) throw invalid("the model was freed");
      return this.#core;
    }
    [CHECKED]() {
      return { core: this.#alive(), table: (x) => newTable(x, this.columns), codes: (y) => levelCodes(y, this.classes) };
    }
    get kind() {
      return this.#info.kind_name;
    }
    get method() {
      return METHODS[this.#info.method];
    }
    get numClasses() {
      return this.#info.num_classes;
    }
    get numSamples() {
      return this.#info.num_samples;
    }
    get numTrees() {
      return this.#info.num_trees;
    }
    get classOrder() {
      return Array.from(this.#info.class_order, (c) => this.classes[c]);
    }
    get referenceClass() {
      return this.#info.reference_class < 0 ? null : this.classes[this.#info.reference_class];
    }
    fitResults() {
      return results(this.#alive().fit_results());
    }
    // R's summary() (and print()) of the model, line for line; newData, newY: test data, for the held-out errors
    summary(test = {}) {
      const errors = this.#heldOut(test);
      return withHeldOut(guardedCore(() => this.#alive().summary()), errors);
    }
    #heldOut(test) {
      return heldOut(this.#alive(), test, (x) => newTable(x, this.columns), (y) => this.#codes(y));
    }
    #codes(y) {
      const index = new Map(this.classes.map((c, k) => [c, k]));
      const texts = new Map(this.classes.map((c, k) => [String(c), k]));
      return Int32Array.from(y, (v) => {
        const k = index.get(v) ?? texts.get(String(v));
        if (k === undefined) throw invalid(`${String(v)} is not a class of the model`);
        return k;
      });
    }
    // The numbers of summary() by the names of the list that R's summary() returns
    summaryValues(test = {}) {
      const first = { pred_type: "multiclass", multiclass_method: this.method, classes: [...this.classes] }, errors = this.#heldOut(test);
      return { ...summaryValuesOf(this.#alive().summary_values(), first), ...singles(errors) };
    }
    covariances() {
      return this.#alive().covariances();
    }
    // The diagnostics of the number of leaves of every forest and of the probability of every class at rows of the training data, as BartMachine's
    async bartMachineConvergenceDiagnostics(x = null, options = {}) {
      const entries = await diagnose(this.#alive(), (data) => newTable(data, this.columns), x, options);
      return new ConvergenceDiagnostics(entries, (given, maxRowsShown) => this.#alive().convergence_text(given, maxRowsShown));
    }
    async #probabilities(x, options, withDraws) {
      const coreModel = this.#alive();
      const [table, rows] = newData(coreModel, x, this.columns, options);
      return [await run(options, () => coreModel.probabilities(table, rows, threads(options), withDraws)), rows];
    }
    async predict(x, options = {}) {
      const [[mean], rows] = await this.#probabilities(x, options, false);
      return new Matrix(mean, rows, this.numClasses);
    }
    async predictClass(x, options = {}) {
      return this.#mostProbable(await this.predict(x, options));
    }
    #mostProbable(p) {
      return Array.from({ length: p.rows }, (_, i) => {
        let best = 0;
        for (let k = 1; k < p.columns; k++) if (p.get(i, k) > p.get(i, best)) best = k;
        return this.classes[best];
      });
    }
    async bartMachineGetPosterior(x, options = {}) {
      const [[, draws], rows] = await this.#probabilities(x, options, true);
      return { data: draws, dims: [rows, this.numSamples, this.numClasses] };
    }
    async calcCredibleIntervals(x, options = {}) {
      const coreModel = this.#alive();
      const [table, rows] = newData(coreModel, x, this.columns, options);
      const data = await run(options, () => coreModel.credible_intervals(table, rows, threads(options), options.confLevel ?? 0.95));
      return { data, dims: [rows, 2, this.numClasses] };
    }
    // R's pd_plot(): the average probability of every class over the rows of x if feature j had each of the values in all of them (values x draws x
    // classes), and the plot, a panel per class
    async pdPlot(x, j, values, options = {}) {
      const coreModel = this.#alive();
      const at = Float64Array.from(values, Number);
      const number = indexOf(j, this.features, "feature");
      const [table, rows] = newData(coreModel, x, this.columns, options);
      const data = await run(options, () => coreModel.partial_dependence(table, rows, threads(options), number, at));
      const figure = options.plot ?? true ? dependenceFigure(this, at, data, this.features[number], options.confLevel ?? 0.95) : null;
      return { values: at, averages: { data, dims: [at.length, this.numSamples, this.numClasses] }, figure };
    }
    // R's bart_predict_for_test_data(): the predictions for data whose classes are known, and their errors
    async bartPredictForTestData(newData, newY, options = {}) {
      knownLabels(newY, this.classes);
      const pHat = await this.predict(newData, options);
      return { yHat: this.#mostProbable(pHat), pHat, ...this.errors(newY, pHat) };
    }
    // The share of every feature among the splits of every forest, and the average over the forests (R: investigate_var_importance of a multiclass model)
    investigateVarImportance({ type = "splits" } = {}) {
      const r = results(guardedCore(() => this.#alive().inclusion(byTrees(type))));
      const features = [...this.features], mean = Float64Array.from(r.mean);
      const later = this.method === "sequential" ? " vs later" : "";
      return {
        features,
        forests: Array.from(r.forest_class, (k) => String(this.classes[k]) + later),
        byForest: r.by_forest,
        mean: Object.fromEntries(features.map((name, j) => [name, mean[j]])),
        figure: (given = {}) => new Figure([coreFigure("multiclass_var_importance", { features, mean, num_plot: given.numVarPlot ?? features.length })]),
      };
    }
    errors(y, probabilities) {
      const codes = this.#codes(y);
      const data = probabilities instanceof Matrix ? probabilities.data : Float64Array.from(probabilities);
      return results(guardedCore(() => core.multiclass_errors(codes, data, this.numClasses)));
    }
    toBytes() {
      return this.#alive().serialize();
    }
    async bartMachineSave(path) {
      await io.write(path, this.toBytes());
    }
    free() {
      const coreModel = this.#core;
      this.#core = null;
      coreModel?.free();
    }
    get [Symbol.toStringTag]() {
      return `bartmachine.MulticlassModel: ${this.method}, ${this.numClasses} classes, ${this.numTrees} trees, ${this.numSamples} draws, ${this.features.length} features`;
    }
  }

  // The data and options of a multiclass model as the core takes them; `also`: other names that the function takes
  function multiclassProblem(x, y, options, also = []) {
    const values = ArrayBuffer.isView(y) ? Array.from(y) : y;
    if (!Array.isArray(values)) throw new TypeError("y must be an array");
    if (values.some(isMissing)) throw invalid("the response has missing values");
    const numeric = values.every((v) => typeof v === "number");
    const labels = [...new Set(values)].sort(numeric ? (a, b) => a - b : (a, b) => byBytes(String(a), String(b)));
    if (labels.length < 3) throw invalid(`a multiclass model needs at least 3 classes, and y has ${labels.length}: use bartMachine for 2`);
    const code = new Map(labels.map((label, k) => [label, k]));
    const [table, rows] = trainingTable(x);
    if (rows !== values.length) throw invalid(`the data have ${rows} rows and the response ${values.length} values`);
    const engine = engineOptions(options, table.map((c) => c[0]), [...Object.keys(MULTICLASS_OPTIONS), ...also]);
    const multiclass = {};
    const classCode = (label, what) => {
      if (!code.has(label)) throw invalid(`${what} ${String(label)} is not a class of y`);
      return code.get(label);
    };
    for (const [name, key] of Object.entries(MULTICLASS_OPTIONS)) {
      const value = options[name];
      if (value === undefined || value === null) continue;
      if (key === "method") {
        if (!METHODS.includes(value)) throw invalid(`multiclassMethod must be one of ${METHODS.join(", ")}`);
        multiclass.method = METHODS.indexOf(value);
      } else if (key === "class_order") multiclass.class_order = Int32Array.from(value, (c) => classCode(c, "the class"));
      else if (key === "reference_class") multiclass.reference_class = classCode(value, "referenceClass");
      else {
        if (typeof value !== "number") throw new TypeError(`${name} must be a number`);
        multiclass[key] = value;
      }
    }
    const codes = Int32Array.from(values, (v) => code.get(v));
    return { args: [table, rows, codes, labels.map(String), engine, multiclass, threads(options)], labels, engine, multiclass, names: table.map((c) => c[0]) };
  }

  async function bartMachineMulticlass(x, y, options = {}) {
    waits(options);
    const p = multiclassProblem(x, y, options, ["wait"]);
    if (options.verbose) say(guardedCore(() => core.multiclass_fit_messages(p.labels.length, p.engine, p.multiclass)));
    return fitOrStart(options, (report) => core.fit_multiclass(...p.args, report), () => core.start_multiclass(...p.args), (model) => new MulticlassModel(model, p.labels));
  }

  // ---- Models whose sampler does more than the trees, and Bayesian causal forests

  const EXTENDED_KINDS = [30, 31, 32, 33, 35, 36, 37, 38], BCF_KIND = 34;
  const LINKS = ["probit", "cloglog"];

  class ExtendedModel extends CheckedModel {
    #core;
    #info;
    #inOrder;
    // classes: as they were given for the fit; order: the names of the columns of the training data in their order, which a file does not hold
    constructor(coreModel, classes = null, order = null) {
      super();
      this.#core = coreModel;
      this.#info = coreModel.info();
      const { labels, ordinal } = this.#info;
      const given = classes ?? (labels.length === 0 ? null : ordinal ? [...labels] : [labels[1], labels[0]]);
      /** The labels of an ordinal model, from the lowest, or the two of a classification, that whose probability is predicted last; null for a regression */
      this.classes = given === null ? null : Object.freeze([...given]);
      this.linearCovariates = Object.freeze([...this.#info.linear_covariates]);
      this.randomIntercepts = this.#info.random_intercepts === "" ? null : this.#info.random_intercepts;
      this.groups = Object.freeze([...this.#info.groups]);
      const trees = this.trees();
      const known = new Map(trees.columns.map((c) => [c.name, c.levels]));
      trees.free();
      for (const name of this.linearCovariates) known.set(name, null);
      if (this.randomIntercepts !== null) known.set(this.randomIntercepts, this.groups);
      // without a linear part and random intercepts the trees have every column, in the order of the training data
      this.#inOrder = order !== null || (this.linearCovariates.length === 0 && this.randomIntercepts === null);
      this.columns = Object.freeze((order ?? [...known.keys()]).map((name) => Object.freeze({ name, levels: known.get(name) })));
    }
    static fromBytes(bytes) {
      if (!(bytes instanceof Uint8Array)) throw new TypeError("the bytes of a model must be a Uint8Array (or a Buffer)");
      return new ExtendedModel(guardedCore(() => core.deserialize_extended(bytes)));
    }
    #alive() {
      if (this.#core === null) throw invalid("the model was freed");
      return this.#core;
    }
    [CHECKED]() {
      return { core: this.#alive(), table: (x) => this.#table(x, {}), codes: (y) => (this.classes === null ? floats(y, "newY") : levelCodes(y, this.classes)) };
    }
    get kind() {
      return this.#info.kind_name;
    }
    get classification() {
      return this.#info.classification;
    }
    get ordinal() {
      return this.#info.ordinal;
    }
    get censored() {
      return this.#info.censored;
    }
    get heteroskedastic() {
      return this.#info.heteroskedastic;
    }
    // Whether it is a model of log(y): the predictions, their draws and the intervals are on the scale of y, all else on that of log(y)
    get logResponse() {
      return this.#info.log_response;
    }
    // The probability of the quantile that the model is of, which its predictions, their draws and the credible intervals are then of; null: none
    get quantile() {
      return Number.isNaN(this.#info.quantile) ? null : this.#info.quantile;
    }
    // Whether the errors are a Dirichlet-process mixture of normals: the predictions are E(y | x), and the prediction intervals those of the mixture
    get nonparametricErrors() {
      return this.#info.nonparametric_errors;
    }
    get numSamples() {
      return this.#info.num_samples;
    }
    // The trees as a model of their own, for what is asked about trees; its predictions leave the other parts out
    trees() {
      return new BartMachine(this.#alive().trees());
    }
    // R's bart_machine_convergence_diagnostics(), as BartMachine's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its trees()
    async bartMachineConvergenceDiagnostics(x = null, options = {}) {
      return new ConvergenceDiagnostics(await diagnose(this.#alive(), (data) => this.#table(data, {}), x, options));
    }

    // R's pd_plot() of an ordinal model: the average probability of every level over the rows of x if j, a feature of trees() or the name of a linear covariate, had each of
    // the values (values x draws x levels), the same of the latent mean (values x draws), and the plot of the probabilities, a panel per level
    async pdPlot(x, j, values, options = {}) {
      if (!this.ordinal) throw invalid("pdPlot is for ordinal models here: R has none for the others with additions to the sampler");
      const coreModel = this.#alive();
      const features = [...this.trees().features, ...this.linearCovariates];
      const at = Float64Array.from(values, Number);
      const number = indexOf(j, features, "feature");
      const [table, rows] = newData(coreModel, x, this.columns, options);
      const { averages, latent } = results(await run(options, () => coreModel.partial_dependence(table, rows, threads(options), number, at)));
      const figure = options.plot ?? true ? dependenceFigure(this, at, averages.data, features[number], options.confLevel ?? 0.95) : null;
      return { values: at, averages: { data: averages.data, dims: [at.length, this.numSamples, this.classes.length] }, latent, figure };
    }
    getLinearPart() {
      return results(guardedCore(() => this.#alive().linear_part()));
    }
    getCutpoints() {
      return results(guardedCore(() => this.#alive().cutpoints())).cutpoints;
    }
    // R's get_error_density() of a model with nonparametricErrors
    async getErrorDensity(options = {}) {
      const coreModel = this.#alive();
      const grid = isGiven(options.grid) ? Float64Array.from(options.grid, Number) : new Float64Array(0);
      if (isGiven(options.grid) && grid.length === 0) throw invalid("the grid must have a point");
      return results(await run(options, () => coreModel.error_density(threads(options), grid, options.confLevel ?? 0.95)));
    }
    fitResults() {
      return results(this.#alive().fit_results());
    }
    summary(test = {}) {
      const errors = this.#heldOut(test);
      return withHeldOut(guardedCore(() => this.#alive().summary()), errors);
    }
    #heldOut(test) {
      const levels = (y) => {
        knownLabels(y, this.classes);
        return Float64Array.from(y, (v) => this.classes.map(String).indexOf(String(v)));
      };
      const codes = (y) => (this.ordinal ? levels(y) : this.classification ? classCodes(y, this.classes) : floats(y, "newY"));
      const errors = heldOut(this.#alive(), test, (x) => this.#table(x, {}), codes);
      if (errors !== null) warnOfUnreliableMeans(results(errors), test.newY.length, test);
      return errors;
    }
    // The numbers of summary(), and R's tidy() and glance(), as BartMachine's
    summaryValues(test = {}) {
      const first = this.ordinal ? { pred_type: "ordinal" } : { pred_type: this.classification ? "classification" : "regression", rhat_of: "f(x)" };
      const errors = this.#heldOut(test);
      return { ...summaryValuesOf(this.#alive().summary_values(), first), ...singles(errors) };
    }
    tidy(options = {}) {
      return this.trees().tidy(options);
    }
    checkAssumptionErrorNormality(options = {}) {
      return this.trees().checkAssumptionErrorNormality(options);
    }
    glance() {
      return glanceOf(this.summaryValues());
    }
    #table(x, options) {
      if (!this.#inOrder && (x instanceof Matrix || named(x) === null)) {
        throw invalid("a model that was loaded does not know the order of the columns of its training data: give the columns by name");
      }
      return newData(this.#alive(), x, this.columns, options);
    }
    async predict(x, options = {}) {
      const coreModel = this.#alive();
      const table = this.#table(x, options);
      const via = summaryOf(options);
      const r = results(await run(options, () => coreModel.predict(...table, threads(options), options.confLevel ?? 0.95, options.keepDraws ?? false, via)));
      warnOfUnreliableMeans(r, r.mean.length, options);
      return r;
    }
    // R's bart_predict_for_test_data() of a quantile model: the predicted quantiles for data whose response is known, and their errors
    async bartPredictForTestData(newData, newY, options = {}) {
      if (this.quantile === null) throw invalid("bartPredictForTestData is for quantile models here: summaryValues({ newData, newY }) has the errors of the others");
      const y = floats(newY, "newY"), yHat = (await this.predict(newData, { ...options, keepDraws: false })).y_hat;
      const [check_loss, PseudoR1, share_below] = guardedCore(() => core.quantile_errors(y, yHat, this.quantile));
      return { yHat, check_loss, PseudoR1, share_below, e: y.map((v, i) => v - yHat[i]) };
    }
    // R's bart_machine_get_sd_posterior(): the draws of the standard deviation of the noise at each row, rows x draws
    async bartMachineGetSdPosterior(newData, options = {}) {
      if (!this.heteroskedastic) throw invalid("This model was not built with heteroskedastic = true.");
      return (await this.predict(newData, { ...options, keepDraws: true })).sd_draws;
    }
    async predictClass(x, options = {}) {
      if (this.classes === null) throw invalid("the model is a regression");
      const r = await this.predict(x, { ...options, keepDraws: false });
      const probRuleClass = options.probRuleClass ?? 0.5;
      return Array.from(this.ordinal ? r.class : r.mean, (v) => this.classes[this.ordinal ? v : v > probRuleClass ? 1 : 0]);
    }
    async bartMachineAftSurvival(x, times, options = {}) {
      const coreModel = this.#alive();
      const table = this.#table(x, options);
      const { logScale = true, rmstHorizon = null, confLevel = 0.95, keepDraws = false } = options;
      const at = Float64Array.from(times, Number);
      return results(await run(options, () => coreModel.aft_survival(...table, threads(options), at, logScale, rmstHorizon ?? NaN, confLevel, keepDraws)));
    }
    toBytes() {
      return this.#alive().serialize();
    }
    async bartMachineSave(path) {
      await io.write(path, this.toBytes());
    }
    free() {
      const coreModel = this.#core;
      this.#core = null;
      coreModel?.free();
    }
    get [Symbol.toStringTag]() {
      return `bartmachine.ExtendedModel: ${this.kind}, ${this.numSamples} draws`;
    }
  }

  const isGiven = (value) => value !== undefined && value !== null;

  // The linear part and the random intercepts, as the core takes them
  function parts(options, names) {
    const out = {};
    if (isGiven(options.linearCovariates)) {
      out.linear_covariates = typeof options.linearCovariates === "string" ? [options.linearCovariates] : Array.from(options.linearCovariates, String);
    }
    if (isGiven(options.randomIntercepts)) out.random_intercepts = String(options.randomIntercepts);
    for (const name of [...(out.linear_covariates ?? []), ...(isGiven(options.randomIntercepts) ? [out.random_intercepts] : [])]) indexOf(name, names);
    return out;
  }

  // printTreeIllustrations, R's print_tree_illustrations = TRUE: refused before a model is built where there are no files, or (several) for three or more classes
  function illustrationsAsked(options, several = false) {
    const asked = options.printTreeIllustrations ?? false;
    if (typeof asked !== "boolean") throw new TypeError("printTreeIllustrations must be a boolean");
    if (asked && several) throw invalid("printTreeIllustrations is not available for models of three or more classes");
    if (asked && !io.files) throw invalid("printTreeIllustrations writes files to the working directory, and a browser has none");
    return asked;
  }
  // the trees of every posterior sample of a model that was just built (in its class here), to files in the working directory
  async function illustrate(model, options) {
    const trees = model[CORE](), { numSamples } = model;
    if (options.verbose) say(trees.tree_illustrations_message());
    for (let g = 0; g < numSamples; g++) {
      options.signal?.throwIfAborted();
      await io.write(`BART_sample_${String(g + 1).padStart(5, "0")}.png`, guardedCore(() => trees.tree_illustration(g)));
    }
  }

  // The option wait, R's: false for a build in the background, which a progress function and a signal cannot follow
  function waits(options) {
    const wait = options.wait ?? true;
    if (typeof wait !== "boolean") throw new TypeError("wait must be a boolean");
    if (wait) return true;
    if (core.start_fit === undefined) {
      throw new BartError("wait: false is not supported here: WebAssembly has no threads to build a model on in the background. Call bartMachine() from a Web Worker instead", "FAILED");
    }
    if (isGiven(options.onProgress) || isGiven(options.signal)) {
      throw invalid("onProgress and signal are for wait: true: use bartMachineProgress() and bartMachineStop() of the build instead");
    }
    return false;
  }

  /** A model that is being built in the background, by wait: false of the functions that build one; bartMachineWait() gives the model */
  class BartMachineBuild {
    #core;
    #complete;
    #model = null;
    // complete(model of the core, build of the core) makes what bartMachineWait() gives, and is asked once
    constructor(coreBuild, complete) {
      this.#core = coreBuild;
      this.#complete = complete;
    }
    // R's bart_machine_progress(). The convergence is calculated here, on JavaScript's thread
    bartMachineProgress({ verbose = false, convergence = true } = {}) {
      const now = guardedCore(() => this.#core.progress(convergence));
      if (verbose) say(core.build_text(now, false));
      return BartMachineBuild.#progressOf(now);
    }
    static #progressOf(now) {
      const of = Object.fromEntries(now.map(([name, , values]) => [name, values])), known = (value) => (value === undefined || Number.isNaN(value) ? null : value);
      const { models = null } = of, single = (name) => of[`convergence_${name}`][0];
      return {
        iterations: models === null ? Array.from(of.iterations) : new Matrix(of.iterations, of.iterations.length / models.length, models.length),
        numIterations: models === null ? of.num_iterations[0] : Array.from(of.num_iterations), numSamplesCompleted: of.num_samples_completed[0], numSamples: of.num_samples[0],
        progress: of.progress[0], done: of.done[0] !== 0, stopped: of.stopped[0] !== 0, failed: of.failed[0] !== 0, timeElapsedInMin: of.time_elapsed_in_min[0],
        timeRemainingEstimate: known(of.time_remaining_estimate[0]), models, crossValidated: known(of.cross_validated?.[0]),
        convergence: of.convergence_quantity === undefined ? null : {
          diagnostics: { quantity: of.convergence_quantity, rhat: of.convergence_rhat, essBulk: of.convergence_ess_bulk, essTail: of.convergence_ess_tail },
          numRows: single("num_rows"), numChains: single("num_chains"), numDrawsPerChain: single("num_draws_per_chain"), every: single("every"), reason: single("reason") || null,
        },
        samplingError: known(of.sampling_error?.[0]),
      };
    }
    // R's bart_machine_watch(). What takes time is done on a thread of Node's pool, and only while it looks
    async bartMachineWatch({ timeDelayInSeconds = 5, onPlot = null, verbose = false, signal } = {}) {
      if (timeDelayInSeconds !== null && !(typeof timeDelayInSeconds === "number" && timeDelayInSeconds >= 0.1 && timeDelayInSeconds < Infinity)) {
        throw invalid("timeDelayInSeconds must be a number of at least 0.1, or null to plot once");
      }
      if (isGiven(onPlot) && typeof onPlot !== "function") throw new TypeError("onPlot must be a function");
      for (;;) {
        signal?.throwIfAborted();
        const [seen, picture] = await run({}, () => this.#core.look());
        signal?.throwIfAborted();
        if (verbose) say(core.build_text(seen, false));
        const of = Object.fromEntries(seen.map(([name, , values]) => [name, values]));
        const draws = { chain: of.draws_chain, iteration: of.draws_iteration, ...(of.draws_sigsq && { sigsq: of.draws_sigsq }), numLeaves: of.draws_num_leaves };
        const now = { ...BartMachineBuild.#progressOf(seen), draws, figure: picture && new Figure([picture]) };
        const goOn = now.figure === null || (await onPlot?.(now)) !== false;
        if (now.done || timeDelayInSeconds === null || !goOn) return now;
        const until = performance.now() + 1000 * timeDelayInSeconds;
        while (performance.now() < until && !this.bartMachineProgress({ convergence: false }).done) {
          signal?.throwIfAborted();
          await new Promise((resolve) => setTimeout(resolve, Math.min(20, Math.max(1, until - performance.now()))));
        }
      }
    }
    // R's bart_machine_stop(), which returns at once
    bartMachineStop({ verbose = false } = {}) {
      const wasRunning = guardedCore(() => this.#core.stop());
      if (verbose) say(core.build_stop_text(wasRunning));
      return this;
    }
    // R's bart_machine_wait(). It asks now and then, so that neither JavaScript nor a thread of Node's pool waits
    async bartMachineWait({ signal } = {}) {
      while (this.#model === null && !this.bartMachineProgress({ convergence: false }).done) {
        signal?.throwIfAborted();
        await new Promise((resolve) => setTimeout(resolve, 10));
      }
      signal?.throwIfAborted();
      this.#model ??= this.#complete(guardedCore(() => this.#core.model()), this.#core);
      return this.#model;
    }
    free() {
      this.#core.free();
    }
    toString() {
      return core.build_text(guardedCore(() => this.#core.progress(true)), true).trimEnd();
    }
  }

  // The model of a fit or, with wait: false, the build. fit(report) and start() are jobs of the core, complete(model of the core) makes the model
  async function fitOrStart(options, fit, start, complete) {
    return waits(options) ? complete(await run(options, fit)) : new BartMachineBuild(await run({}, start), complete);
  }

  // R's bartMachine() with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic, nonparametric_errors
  async function bartMachineExtended(x, y, options = {}) {
    waits(options);
    const own = ["linearCovariates", "randomIntercepts", "censored", "yUpper", "heteroskedastic", "numVarianceTrees", "variancePriorSd", "probRuleClass",
      "printTreeIllustrations", "wait"];
    const drawn = illustrationsAsked(options);
    const p = problem(x, y, options, own);
    const extended = parts(options, p.names);
    const response = p.args[1];
    if (isGiven(options.censored)) {
      if (isGiven(options.yUpper)) throw invalid("give censored or yUpper, not both");
      const flags = Array.from(options.censored);
      if (flags.length !== p.rows || !flags.every((v) => [true, false, 0, 1].includes(v))) {
        throw invalid(`censored must be true or false for every row of the data (${p.rows})`);
      }
      extended.y_upper = Float64Array.from(flags, (flag, i) => (flag ? Infinity : response[i]));
    } else if (isGiven(options.yUpper)) extended.y_upper = vector("yUpper", options.yUpper, p.rows);
    for (const [name, key, type] of [["heteroskedastic", "heteroskedastic", "boolean"], ["numVarianceTrees", "num_variance_trees", "number"],
      ["variancePriorSd", "variance_prior_sd", "number"], ["probRuleClass", "prob_rule", "number"]]) {
      if (!isGiven(options[name])) continue;
      if (typeof options[name] !== type) throw new TypeError(`${name} must be a ${type}`);
      extended[key] = options[name];
    }
    if (p.classes !== null) extended.labels = [String(p.classes[1]), String(p.classes[0])];
    if (options.verbose) say(guardedCore(() => core.extended_fit_messages(p.args[0], p.rows, p.classes !== null, p.engine, extended, false, p.target, p.whole)));
    return fitOrStart(options, (report) => core.fit_extended(...p.args, report, extended), () => core.start_extended(...p.args, extended),
      completeExtended(p.classes, p.names, drawn, options));
  }

  const completeExtended = (classes, names, drawn, options) => async (coreModel) => {
    const model = new ExtendedModel(coreModel, classes, names);
    if (drawn) await illustrate(model.trees(), options);
    return model;
  };

  // The problem of an ordinal response, whose levels are options.levels from the lowest to the highest
  function ordinalProblem(x, y, options, also = []) {
    const { levels } = options;
    if (!Array.isArray(levels)) throw new TypeError("give the levels of y in an array, from the lowest to the highest");
    const code = new Map(levels.map((level, k) => [level, k]));
    if (code.size !== levels.length) throw invalid("two levels are the same");
    const codes = Int32Array.from(y, (v) => {
      if (!code.has(v)) throw invalid(`${String(v)} in y is missing or not one of the levels`);
      return code.get(v);
    });
    const [table, rows] = trainingTable(x);
    if (rows !== codes.length) throw invalid(`the data have ${rows} rows and the response ${codes.length} values`);
    const names = table.map((c) => c[0]);
    const engine = engineOptions(options, names, [...ORDINAL_OPTIONS, ...also]);
    const extended = { ...parts(options, names), ordinal_link: oneOf(options.ordinalLink ?? "probit", LINKS, "ordinalLink"), labels: levels.map(String) };
    return { args: [table, rows, codes, engine, extended, threads(options)], levels, names, rows, engine, extended };
  }

  // Whether the options name the levels of an ordinal response; its other options need them
  function isOrdinal(options) {
    if (isGiven(options.levels)) {
      if (isGiven(options.classification) || isGiven(options.positiveClass)) throw invalid("classification and positiveClass are for a response of two classes, and y is ordinal");
      return true;
    }
    for (const name of ORDINAL_OPTIONS) {
      if (isGiven(options[name])) throw new TypeError(`${name} is for an ordinal response here: give its levels from the lowest to the highest`);
    }
    return false;
  }

  // One of the functions with many ordinal models of the core: the names of the features and the results
  async function ordinalFunction(x, y, options, also, what, args) {
    const p = ordinalProblem(x, y, options, also);
    const { features, results: entries } = await run(options, (report) => core.ordinal_function(...p.args, report, what, args));
    return { p, features, entries };
  }

  // R's bartMachine() with an ordered factor of three or more levels: levels, from the lowest to the highest, each of which occurs in y
  async function bartMachineOrdinal(x, y, levels, options = {}) {
    waits(options);
    const p = ordinalProblem(x, y, { ...options, levels }, ["printTreeIllustrations", "wait"]), drawn = illustrationsAsked(options);
    if (options.verbose) say(guardedCore(() => core.extended_fit_messages(p.args[0], p.rows, false, p.engine, p.extended, true, "1", false)));
    return fitOrStart(options, (report) => core.fit_ordinal(...p.args, report), () => core.start_ordinal(...p.args), completeExtended(levels, p.names, drawn, options));
  }

  class BcfModel extends CheckedModel {
    #core;
    #info;
    constructor(coreModel) {
      super();
      this.#core = coreModel;
      this.#info = coreModel.info();
      this.columns = Object.freeze(this.#info.columns.map(([name, levels]) => Object.freeze({ name, levels })));
    }
    static fromBytes(bytes) {
      if (!(bytes instanceof Uint8Array)) throw new TypeError("the bytes of a model must be a Uint8Array (or a Buffer)");
      return new BcfModel(guardedCore(() => core.deserialize_bcf(bytes)));
    }
    #alive() {
      if (this.#core === null) throw invalid("the model was freed");
      return this.#core;
    }
    [CHECKED]() {
      return { core: this.#alive(), table: (x) => newTable(x, this.columns), codes: (y) => floats(y, "newY") };
    }
    get kind() {
      return "bcf";
    }
    get numSamples() {
      return this.#info.num_samples;
    }
    get numTrees() {
      return this.#info.num_trees;
    }
    get numEffectTrees() {
      return this.#info.num_effect_trees;
    }
    get estimatedPropensity() {
      return this.#info.estimated_propensity;
    }
    /** As CausalModel's: estimand (ATE, ATT, ATC), estimate, sd, lower, upper, n; not of a loaded model */
    estimates() {
      const s = this.summaryValues();
      if (s.estimates === undefined) throw invalid("a loaded model has only the draws of the average effect: summaryValues().ate_draws");
      const e = s.estimates;
      return { estimand: ["ATE", "ATT", "ATC"], estimate: e.column(0), sd: e.column(1), lower: e.column(2), upper: e.column(3), n: s.num_averaged };
    }
    // R's tidy() and augment() of bart_machine_causal(method = "bcf"), as CausalModel's; confLevel is by default that of the fit
    tidy({ confLevel = null } = {}) {
      const e = this.estimates();
      if (given(confLevel)) return tidyEffects(this.summaryValues(), confLevel);
      return e.estimand.map((term, i) => ({ term, estimate: e.estimate[i], "std.error": e.sd[i], "conf.low": e.lower[i], "conf.high": e.upper[i], n: e.n[i] }));
    }
    augment(x, treatment) {
      return augmentEffects(this.fitResults(), x, treatment);
    }
    summaryValues() {
      return results(this.#alive().summary());
    }
    fitResults() {
      return results(this.#alive().fit_results());
    }
    // The text that R prints, line for line
    summary() {
      return guardedCore(() => this.#alive().summary_text());
    }
    // R's bcf_effects()
    async bcfEffects(x, options = {}) {
      const coreModel = this.#alive();
      const [table, rows] = newData(coreModel, x, this.columns, options);
      const scores = isGiven(options.propensity) ? vector("propensity", options.propensity, rows) : null;
      return results(await run(options, () => coreModel.effects(table, rows, threads(options), scores, options.confLevel ?? 0.95)));
    }
    toBytes() {
      return this.#alive().serialize();
    }
    async bartMachineSave(path) {
      await io.write(path, this.toBytes());
    }
    free() {
      const coreModel = this.#core;
      this.#core = null;
      coreModel?.free();
    }
    get [Symbol.toStringTag]() {
      return `bartmachine.BcfModel: ${this.numTrees} and ${this.numEffectTrees} trees, ${this.numSamples} draws`;
    }
  }

  // R's bart_machine_bcf(): the options of bartMachine() are those of mu, whose defaults are the engine's for this model
  async function bartMachineBcf(x, treatment, y, options = {}) {
    waits(options);
    const own = { numEffectTrees: "number", effectAlpha: "number", effectBeta: "number", effectK: "number", overlapCut: "number", excludeFlagged: "boolean", confLevel: "number", impute: "boolean" };
    const [table, rows] = trainingTable(x);
    const engine = engineOptions(options, table.map((c) => c[0]), [...Object.keys(own), "propensity", "overlapRule", "wait"]);
    const bcf = {};
    for (const [name, type] of Object.entries(own)) {
      if (!isGiven(options[name])) continue;
      if (typeof options[name] !== type) throw new TypeError(`${name} must be a ${type}`);
      bcf[snake(name)] = options[name];
    }
    if (isGiven(options.overlapRule)) bcf.overlap_chisq = oneOf(options.overlapRule, ["sd", "chisq"], "overlapRule") === 1;
    if (isGiven(options.propensity)) bcf.propensity_scores = vector("propensity", options.propensity, rows);
    const z = vector("treatment", treatment, rows), response = vector("y", y, rows);
    if (options.verbose) say(guardedCore(() => core.bcf_fit_messages(engine, bcf)));
    const args = [table, rows, z, response, engine, bcf, threads(options)];
    return fitOrStart(options, (report) => core.fit_bcf(...args, report), () => core.start_bcf(...args), fittedAs(BcfModel));
  }

  function fromBytes(bytes, options = {}) {
    if (!(bytes instanceof Uint8Array)) throw new TypeError("the bytes of a model must be a Uint8Array (or a Buffer)");
    const kind = guardedCore(() => core.kind_of(bytes));
    if (kind >= 20 && kind <= 23) {
      if (options.classes !== undefined && options.classes !== null) throw invalid("a multiclass model holds the labels of its classes");
      return MulticlassModel.fromBytes(bytes);
    }
    const name = Object.keys(KINDS).find((k) => KINDS[k] === kind);
    if (name) {
      if (options.classes !== undefined && options.classes !== null) throw invalid("only a classification has classes");
      return new WRAPPER_CLASSES[name](guardedCore(() => core.deserialize_wrapper(bytes)));
    }
    if (EXTENDED_KINDS.includes(kind) || kind === BCF_KIND) {
      if (options.classes !== undefined && options.classes !== null) throw invalid("only a classification has classes");
      return kind === BCF_KIND ? BcfModel.fromBytes(bytes) : ExtendedModel.fromBytes(bytes);
    }
    try {
      return new BartMachine(core.deserialize(bytes), options.classes ?? null);
    } catch (e) {
      throw toError(e);
    }
  }

  async function bartMachineLoad(path, options = {}) {
    return fromBytes(await io.read(path), options);
  }

  function refuseMulticlassOptions(options) {
    for (const name of Object.keys(MULTICLASS_OPTIONS)) {
      if (options[name] !== undefined && options[name] !== null) throw new TypeError(`${name} is an option of models of three or more classes, and y has fewer`);
    }
  }

  const withoutMulticlassOptions = (options) => Object.fromEntries(Object.entries(options).filter(([name]) => !(name in MULTICLASS_OPTIONS)));

  async function bartMachine(x, y, options = {}) {
    const several = multiclassLabels(y, options.classification, options.positiveClass), drawn = illustrationsAsked(options, several);
    waits(options);
    if (several) {
      const { classification, printTreeIllustrations, ...rest } = options;
      return bartMachineMulticlass(x, y, rest);
    }
    refuseMulticlassOptions(options);
    if (options.responseTransform === "log" || isGiven(options.quantile) || options.nonparametricErrors === true) return bartMachineExtended(x, y, withoutMulticlassOptions(options));
    const p = problem(x, y, options, ["printTreeIllustrations", "wait"]);
    if (options.verbose) say(guardedCore(() => core.fit_messages(p.args[0], p.rows, p.args[2], p.engine, p.target, p.whole)));
    return fitOrStart(options, (report) => core.fit(...p.args, report), () => core.start_fit(...p.args), async (coreModel) => {
      const model = new BartMachine(coreModel, p.classes);
      if (drawn) await illustrate(model, options);
      return model;
    });
  }

  // R's bartMachineArr(bartMachine(x, y, ...), R = numModels): the model that bartMachine() gives and numModels - 1 more of the same data and options with other
  // trees (the engine's replicates, whose seeds follow from seed), bit for bit. predictBartMachineArr() averages their predictions as R's predict() of a
  // bartMachineArr. onProgress is called for the first model, then for the others.
  async function bartMachineArr(x, y, numModels = 10, options = {}) {
    if (!(Number.isInteger(numModels) && numModels >= 1)) throw invalid("numModels must be an integer of at least 1");
    if (multiclassLabels(y, options.classification, options.positiveClass)) throw invalid("an array of models is for regressions and classifications of two classes");
    if (options.responseTransform === "log") throw invalid("responseTransform is not for an array of models: give the logarithm of y");
    if (isGiven(options.quantile)) throw invalid("bartMachineArr() does not support quantile models");
    if (options.nonparametricErrors) throw invalid("nonparametricErrors is not for an array of models");
    const p = problem(x, y, options);
    const first = await bartMachine(x, y, options);
    if (numModels === 1) return [first];
    const more = await run(options, (report) => core.replicates(...p.args, report, numModels - 1));
    return [first, ...Array.from(more, (m) => new BartMachine(m, p.classes))];
  }

  // Results of the core as an object, without the folds, which are given from 0
  const withoutFolds = (entries) => {
    const { folds, ...rest } = results(entries);
    return [Int32Array.from(folds, (f) => f - 1), rest];
  };

  // The options heteroskedastic, numVarianceTrees and variancePriorSd of kFoldCv() and bartMachineCV() as the core takes them
  function varianceForest(options) {
    const forest = {};
    for (const [name, key, type] of [["heteroskedastic", "heteroskedastic", "boolean"], ["numVarianceTrees", "num_variance_trees", "number"],
      ["variancePriorSd", "variance_prior_sd", "number"]]) {
      if (!isGiven(options[name])) continue;
      if (typeof options[name] !== type) throw new TypeError(`${name} must be a ${type}`);
      forest[key] = options[name];
    }
    return forest;
  }

  async function kFoldCv(x, y, grid = {}, options = {}) {
    const own = ["kFolds", "foldsVec", "lossFunction", "probRuleClass", "heteroskedastic", "numVarianceTrees", "variancePriorSd", "summarizePosteriorVia"];
    const via = summaryOf(options);
    const ordinal = isOrdinal(options), forest = varianceForest(options);
    const ofNoise = forest.heteroskedastic || forest.variance_prior_sd !== undefined; // the engine refuses the prior without heteroskedastic models
    if (ordinal && ofNoise) throw invalid("heteroskedastic needs a numeric response");
    if (ordinal && via !== "mean") throw invalid("summarizePosteriorVia is for regression: the predictions of this model are the posterior means of class probabilities");
    let names, points;
    if (Array.isArray(grid)) {
      // a list of points, e.g. to pair nu and q as R's nu_q_cvs
      if (grid.length === 0) throw invalid("the grid has no points");
      points = grid.map((point) => ({ ...point }));
      names = Object.keys(points[0]);
      const same = (point) => Object.keys(point).length === names.length && names.every((name) => name in point);
      if (!points.every(same)) throw invalid("every point of the grid must have the same names");
    } else {
      names = Object.keys(grid);
      points = [{}];
      for (const name of names) points = points.flatMap((point) => Array.from(grid[name], (value) => ({ ...point, [name]: value })));
      if (points.length === 0) throw invalid("a part of the grid is empty");
    }
    for (const name of names) {
      if (!["k", "q", "nu", "alpha", "numTrees"].includes(name)) throw invalid(`${name} cannot be in the grid: it can have k, q, nu, alpha and numTrees`);
    }
    const columns = Object.fromEntries(names.map((name) => [snake(name), (name === "numTrees" ? Int32Array : Float64Array).from(points, (point) => point[name])]));
    const kFolds = options.kFolds ?? 5;
    if (ordinal) {
      const args = { num_points: points.length, folds: foldsOf(options.foldsVec, kFolds), num_folds: kFolds, loss: lossOf(options.lossFunction ?? "rps", ORDINAL_LOSSES) };
      for (const [name, values] of Object.entries(columns)) args[`grid_${name}`] = values;
      const { p, entries } = await ordinalFunction(x, y, options, own, "k_fold_cv", args);
      const [folds, r] = withoutFolds(entries);
      const K = p.levels.length, cells = (K + 1) * (K + 1);
      return {
        points,
        predictions: { data: r.phat.data, dims: [p.rows, K, points.length] },
        folds,
        errors: Object.fromEntries(["misclassification_error", "ranked_probability_score", "brier_score", "log_loss"].map((kind) => [kind, r[kind]])),
        oosError: r.oos_error,
        best: Number.isNaN(r.best[0]) ? null : r.best[0],
        confusionMatrices: points.map((_, i) => new Matrix(r.confusion_matrix.data.slice(cells * i, cells * (i + 1)), K + 1, K + 1)),
        confusionLabels: [...p.levels],
        pointwiseLogDensity: null,
        unreliableMeans: null,
      };
    }
    const p = problem(x, y, options, [...ORDINAL_OPTIONS, ...own]);
    if (ofNoise && p.classes !== null) throw invalid("heteroskedastic needs a numeric response");
    const given = [columns, points.length, foldsOf(options.foldsVec, kFolds), kFolds, lossOf(options.lossFunction ?? "brier", LOSSES)];
    const [folds, r] = withoutFolds(await run(options, (report) => (ofNoise
      ? core.regression_k_fold_cv(...p.args, report, forest, ...given, via)
      : core.k_fold_cv(...p.args, report, ...given, Number(options.probRuleClass ?? 0.5), via))));
    warnOfUnreliableMeans(r, folds.length, options);
    const kinds = "check_loss" in r ? ["check_loss", "PseudoR1", "share_below"] : p.classes === null ? ["L1_err", "L2_err", "rmse", "PseudoRsq"] : ["misclassification_error", "brier_score", "log_loss"];
    if ("log_density" in r) kinds.push("log_density");
    return {
      points,
      predictions: r.y_hat,
      folds,
      errors: Object.fromEntries(kinds.map((kind) => [kind, r[kind]])),
      oosError: r.oos_error,
      best: Number.isNaN(r.best[0]) ? null : r.best[0],
      confusionMatrices: p.classes === null ? null : points.map((_, i) => new Matrix(r.confusion_matrix.data.slice(9 * i, 9 * (i + 1)), 3, 3)),
      confusionLabels: p.classes === null ? null : [p.classes[1], p.classes[0]],
      pointwiseLogDensity: r.pointwise_log_density ?? null,
      unreliableMeans: r.unreliable_means ?? null,
    };
  }

  const CV_OPTIONS = ["numTreesCvs", "kCvs", "nuQCvs", "alphaCvs", "numCutsCvs", "sampleKCvs", "sparseCvs", "heteroskedasticCvs", "kFolds", "foldsVec", "lossFunction", "probRuleClass", "search",
    "searchBudget", "cvChainShare", "shareModels", "heteroskedastic", "numVarianceTrees", "variancePriorSd"];

  // The options of R's bartMachineCV() besides those of the model as the core takes them; one that is not given has the engine's default
  function cvOptions(options, ordinal) {
    const cv = {};
    const given = (name) => options[name] !== undefined && options[name] !== null;
    const list = (name, key, values, whole) => {
      if (values.length === 0) throw invalid(`${name} is empty`); // which the engine would take for its default
      if (!values.every((v) => typeof v === "number" && (!whole || Number.isInteger(v)))) throw invalid(`${name} must be ${whole ? "whole " : ""}numbers`);
      cv[key] = (whole ? Int32Array : Float64Array).from(values);
    };
    if (given("numTreesCvs")) list("numTreesCvs", "num_trees_cvs", Array.from(options.numTreesCvs), true);
    if (given("kCvs")) list("kCvs", "k_cvs", Array.from(options.kCvs), false);
    if (given("alphaCvs")) list("alphaCvs", "alpha_cvs", Array.from(options.alphaCvs), false);
    if (given("numCutsCvs")) list("numCutsCvs", "num_cuts_cvs", Array.from(options.numCutsCvs, (v) => v ?? 0), true);
    for (const [name, key] of [["sampleKCvs", "sample_k_cvs"], ["sparseCvs", "sparse_cvs"], ["heteroskedasticCvs", "heteroskedastic_cvs"]]) {
      if (!given(name)) continue;
      const flags = Array.from(options[name]);
      if (!flags.every((v) => typeof v === "boolean")) throw invalid(`${name} must be true or false values`);
      list(name, key, flags.map(Number), true);
    }
    if (given("heteroskedastic")) {
      if (given("heteroskedasticCvs")) throw invalid("give heteroskedasticCvs or heteroskedastic, not both");
      if (options.heteroskedastic === true) cv.heteroskedastic_cvs = Int32Array.of(1);
    }
    if (given("nuQCvs")) {
      list("nuQCvs", "nu_cvs", Array.from(options.nuQCvs, (pair) => pair[0]), false);
      list("nuQCvs", "q_cvs", Array.from(options.nuQCvs, (pair) => pair[1]), false);
    }
    if (given("foldsVec")) cv.folds = foldsOf(options.foldsVec, options.kFolds ?? 5);
    if (ordinal) cv.loss = lossOf(options.lossFunction ?? "rps", ORDINAL_LOSSES);
    else if (given("lossFunction")) cv.loss = lossOf(options.lossFunction, LOSSES);
    if (given("search")) cv.search = oneOf(options.search, SEARCHES, "search");
    const keys = { kFolds: "num_folds", searchBudget: "search_budget", probRuleClass: "prob_rule", cvChainShare: "cv_chain_share", shareModels: "share_models" };
    for (const [name, key] of Object.entries(keys)) {
      if (!given(name)) continue;
      const type = name === "shareModels" ? "boolean" : "number";
      if (typeof options[name] !== type) throw new TypeError(`${name} must be a ${type}`);
      cv[key] = options[name];
    }
    return cv;
  }

  // R's bartMachineCV(): tries settings by cross-validation and builds the model of all rows with the best one
  async function bartMachineCV(x, y, options = {}) {
    const inBackground = !waits(options);
    for (const [name, instead] of [["numTrees", "numTreesCvs"], ["k", "kCvs"], ["nu", "nuQCvs"], ["q", "nuQCvs"]]) {
      if (options[name] !== undefined && options[name] !== null) throw new TypeError(`${name} is chosen by the cross-validation: give its values as ${instead}`);
    }
    const ordinal = isOrdinal(options);
    const { heteroskedastic: _, ...forest } = varianceForest(options);
    const cv = cvOptions(options, ordinal);
    const several = !ordinal && multiclassLabels(y, options.classification, options.positiveClass), drawn = illustrationsAsked(options, several);
    let tried, fitted, start, make; // make(model of the core, whether it is an extended one)
    if (ordinal) {
      const p = ordinalProblem(x, y, options, [...CV_OPTIONS, "printTreeIllustrations", "wait"]);
      tried = () => core.ordinal_cv_try_messages(p.engine, p.extended, cv);
      fitted = (report) => core.fit_ordinal_cv(...p.args, report, cv);
      start = () => core.start_ordinal_cv(...p.args, cv);
      make = (model) => new ExtendedModel(model, p.levels, p.names);
    } else if (several) {
      const p = multiclassProblem(x, y, options, [...CV_OPTIONS, "printTreeIllustrations", "wait"]);
      tried = () => core.multiclass_cv_try_messages(p.engine, p.multiclass, cv);
      fitted = (report) => core.fit_multiclass_cv(...p.args, report, cv);
      start = () => core.start_multiclass_cv(...p.args, cv);
      make = (model) => new MulticlassModel(model, p.labels);
    } else {
      refuseMulticlassOptions(options);
      const p = problem(x, y, options, [...CV_OPTIONS, "printTreeIllustrations", "wait", ...ORDINAL_OPTIONS, ...Object.keys(MULTICLASS_OPTIONS)]);
      tried = () => core.cv_try_messages(p.args[2], p.engine, cv);
      const prior = forest.variance_prior_sd !== undefined; // which the engine refuses without heteroskedastic models
      if (prior && p.classes !== null) throw invalid("variancePriorSd needs a numeric response");
      if (p.classes === null && (prior || cv.heteroskedastic_cvs?.includes(1))) { // the chosen model is then of one of two kinds
        fitted = (report) => core.fit_regression_cv(...p.args, report, forest, cv, p.whole);
        start = () => core.start_regression_cv(...p.args, forest, cv);
        make = (model, extended) => (extended ? new ExtendedModel(model, null, p.names) : new BartMachine(model, null));
      } else if (options.responseTransform === "log") {
        fitted = (report) => core.fit_extended_cv(...p.args, report, cv);
        start = () => core.start_regression_cv(...p.args, {}, cv);
        make = (model) => new ExtendedModel(model, null, p.names);
      } else {
        fitted = (report) => core.fit_cv(...p.args, report, cv, p.target, p.whole);
        start = () => core.start_cv(...p.args, cv);
        make = (model) => new BartMachine(model, p.classes);
      }
    }
    const complete = async (coreModel, entries, extended) => {
      const model = make(coreModel, extended);
      if (drawn) await illustrate(model instanceof ExtendedModel ? model.trees() : model, options);
      const [folds, all] = withoutFolds(entries);
      const isTrial = ([name]) => name.startsWith("trial_");
      const trials = Object.entries(all).filter(isTrial).map(([name, values]) => [name.slice("trial_".length), values]);
      return {
        model,
        cvStats: Object.fromEntries(Object.entries(all).filter((entry) => !isTrial(entry))),
        folds,
        cvTrials: trials.length === 0 ? null : Object.fromEntries(trials),
      };
    };
    if (inBackground) {
      const build = await run({}, start);
      if (options.verbose) say("bartMachine cross-validates in the background...");
      return new BartMachineBuild(build, (coreModel, coreBuild) => complete(coreModel, coreBuild.stats(), coreBuild.is_extended()));
    }
    if (options.verbose) say(guardedCore(tried));
    const [coreModel, entries, said, extended] = await run(options, fitted);
    if (options.verbose) say(said);
    return complete(coreModel, entries, extended);
  }

  async function covImportanceTest(x, y, options = {}) {
    const ordinal = isOrdinal(options);
    const several = !ordinal && multiclassLabels(y, options.classification, options.positiveClass);
    if (!several) refuseMulticlassOptions(options);
    else if (options.stopAlpha !== undefined && options.stopAlpha !== null) throw invalid("stopAlpha is not for three or more classes: every permutation is done");
    const own = ["covariates", "numPermutations", "stopAlpha"];
    const p = ordinal ? ordinalProblem(x, y, options, own) : (several ? multiclassProblem : problem)(x, y, options, [...ORDINAL_OPTIONS, ...own]);
    const none = options.covariates === undefined || options.covariates === null;
    const which = none ? [] : Array.isArray(options.covariates) ? options.covariates : [options.covariates];
    if (!none && which.length === 0) throw invalid("covariates is empty: leave it out to test all columns");
    const numbers = Int32Array.from(which, (c) => indexOf(c, p.names));
    const numPermutations = options.numPermutations ?? 100;
    if (several) {
      const r = await run(options, (report) => core.multiclass_permutation_test(...p.args, report, numbers, numPermutations));
      const about = numbers.length === 0 ? "bartMachine omnibus test for covariate importance"
        : `bartMachine test for importance of covariate(s): ${Array.from(numbers, (j) => p.names[j]).join(", ")}`;
      return {
        fit: r.fit,
        permutedFits: r.permuted_fits,
        pValue: r.p_value,
        figure: (given = {}) => new Figure([coreFigure("multiclass_permutation_test", { ...r, title: given.title ?? `${about} (multiclass)` })]),
      };
    }
    const { stopAlpha } = options;
    const stopAfter = stopAlpha === undefined || stopAlpha === null ? 0 : guardedCore(() => core.permutation_stop_after(Number(stopAlpha), numPermutations));
    if (ordinal) {
      const args = { columns: numbers, num_permutations: numPermutations, stop_after: stopAfter };
      const { entries } = await ordinalFunction(x, y, options, own, "permutation_test", args);
      const r = results(entries);
      const about = numbers.length === 0 ? "bartMachine omnibus test for covariate importance"
        : `bartMachine test for importance of covariate(s): ${Array.from(numbers, (i) => p.names[i]).join(", ")}`;
      return {
        fit: r.fit[0],
        permutedFits: r.permuted_fits,
        pValue: r.p_value[0],
        figure: (given = {}) =>
          new Figure([coreFigure("ordinal_permutation_test", { fit: r.fit[0], permuted_fits: r.permuted_fits, p_value: r.p_value[0], title: given.title ?? about })]),
      };
    }
    const result = await run(options, (report) => core.permutation_test(...p.args, report, numbers, numPermutations, stopAfter));
    const title = numbers.length === 0 ? "bartMachine omnibus test for covariate importance" : "bartMachine test for importance of covariate(s)";
    const a = { fit: result.fit, permuted_fits: result.permuted_fits, p_value: result.p_value, classification: p.classes !== null, num_rows: p.rows };
    return {
      fit: result.fit,
      permutedFits: result.permuted_fits,
      pValue: result.p_value,
      figure: (given = {}) => new Figure([coreFigure("permutation_test", { ...a, title: given.title ?? title })]),
    };
  }

  // The residuals of the least-squares regression of y on the model matrix of x (dummifyData), as R's linearity_test() takes them: NaN for rows
  // with missing values, which the regression leaves out
  function olsResiduals(x, y) {
    const [table, rows] = trainingTable(x);
    const values = floats(y, "y");
    if (values.length !== rows) throw invalid(`the data have ${rows} rows and the response ${values.length} values`);
    return guardedCore(() => core.ols_residuals(table, values));
  }

  // R's linearity_test(X = x, y = y): whether y depends on x beyond a linear model. BART is fitted to the residuals of the least-squares regression
  // (olsResiduals), and its pseudo R^2 is compared with those of models of numPermutations null draws of them, as in the omnibus covImportanceTest.
  // A regression only; neither x nor y may have missing values.
  //
  // The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage),
  // and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random
  // sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not
  // (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire
  // 2008; re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the
  // leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5% in
  // 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
  async function linearityTest(x, y, options = {}) {
    for (const name of ["covariates", "classification", "positiveClass"]) {
      if (options[name] !== undefined && options[name] !== null) throw new TypeError(`${name} is not an option of the linearity test`);
    }
    const p = problem(x, y, { ...options, classification: false }, ["numPermutations", "stopAlpha"]);
    const numPermutations = options.numPermutations ?? 100;
    const { stopAlpha } = options;
    const stopAfter = stopAlpha === undefined || stopAlpha === null ? 0 : guardedCore(() => core.permutation_stop_after(Number(stopAlpha), numPermutations));
    const result = await run(options, (report) => core.linearity_test(...p.args, report, numPermutations, stopAfter));
    const a = { fit: result.fit, permuted_fits: result.permuted_fits, p_value: result.p_value, classification: false, num_rows: p.rows };
    return {
      fit: result.fit,
      permutedFits: result.permuted_fits,
      pValue: result.p_value,
      figure: (given = {}) => new Figure([coreFigure("permutation_test", { ...a, title: given.title ?? "bartMachine omnibus test for covariate importance" })]),
    };
  }

  // R's dummify_data(): the matrix the trees of a model of x with these options split on (rows x features: an indicator per level of a factor and,
  // with useMissingData and missingIndicators, those of missing values; NaN where a value is missing) and the names of its columns (the features)
  function dummifyData(x, options = {}) {
    const [table, rows] = trainingTable(x);
    const engine = engineOptions(options, table.map((c) => c[0]));
    const [values, features] = guardedCore(() => core.model_matrix(table, rows, options.classification ?? false, engine));
    return { matrix: new Matrix(values, rows, features.length), features: Array.from(features) };
  }

  const floats = (x, name) => {
    if (!(x instanceof Float64Array) && !ArrayBuffer.isView(x) && !Array.isArray(x)) throw new TypeError(`${name} must be an array of numbers`);
    return Float64Array.from(x, (v) => (isMissing(v) ? NaN : Number(v)));
  };

  // The average of the predictions of several models at the rows of x, by the engine (R's predict() of a bartMachineArr). The models must have the
  // same columns (as models of the same data do) and be all regressions or all classifications.
  async function predictBartMachineArr(models, x, options = {}) {
    if (!Array.isArray(models) || models.length === 0 || !models.every((m) => m instanceof BartMachine)) {
      throw invalid("give one or more models (BartMachine)");
    }
    const cores = models.map((m) => m[CORE]());
    const [table, rows] = newData(cores[0], x, models[0].columns, options);
    return run(options, () => core.average_prediction(cores, table, rows, threads(options)));
  }

  // The errors of predictions of y, by the engine, with the bits of R's (the in-sample errors of a model, k_fold_cv)
  function regressionErrors(y, prediction) {
    const [L1_err, L2_err, rmse, PseudoRsq] = guardedCore(() => core.regression_errors(floats(y, "y"), floats(prediction, "prediction")));
    return { L1_err, L2_err, rmse, PseudoRsq };
  }

  // The errors of the probabilities of a class, by the engine, with the bits of R's: y true (or 1) where the row is of that class; the class is
  // predicted where its probability is above probRuleClass (R's prob_rule_class)
  function classificationErrors(y, prob, { probRuleClass = 0.5 } = {}) {
    const actual = Float64Array.from(y, (v) => {
      if (v === true || v === 1) return 1;
      if (v === false || v === 0) return 0;
      throw new TypeError("y must be true (or 1) for the class of the probabilities and false (or 0) otherwise");
    });
    const result = guardedCore(() => core.classification_errors(actual, floats(prob, "prob"), Number(probRuleClass)));
    const counts = Int32Array.from(result.counts);
    const [misclassification_error, brier_score, log_loss] = result.values;
    return { counts: [[counts[0], counts[1]], [counts[2], counts[3]]], misclassification_error, brier_score, log_loss };
  }

  // Sums or means of the rows (ofRows) or the columns of a Matrix (an array of numbers: one column), by the engine in plain double arithmetic and index
  // order: R's averages bit for bit. skipNan: NaN (and null) left out of the sums and counts (none left: a mean is NaN, a sum 0).
  function reduce(x, { ofRows = false, mean = false, skipNan = false } = {}) {
    const m = x instanceof Matrix ? x : new Matrix(Float64Array.from(x, (v) => (isMissing(v) ? NaN : Number(v))), x.length, 1);
    const data = m.data instanceof Float64Array ? m.data : Float64Array.from(m.data);
    return Float64Array.from(guardedCore(() => core.reduce(data, m.rows, m.columns, ofRows, mean, skipNan)));
  }

  async function investigateVarImportance(x, y, options = {}) {
    const { numReplicates = 5, numTrees = 20, type = "splits", ...rest } = options;
    if (!(numReplicates >= 2)) throw invalid("numReplicates must be at least 2");
    let result;
    if (isOrdinal(options)) {
      const args = { num_replicates: numReplicates, count_trees: byTrees(type) ? 1 : 0 };
      const { features, entries } = await ordinalFunction(x, y, { ...rest, numTrees }, [], "replicate_inclusion", args);
      result = { features, shares: results(entries).shares.data };
    } else {
      const p = problem(x, y, { ...rest, numTrees }, ORDINAL_OPTIONS);
      result = await run(options, (report) => core.replicate_inclusion(...p.args, report, numReplicates, byTrees(type)));
    }
    const proportions = new Matrix(result.shares, numReplicates, result.features.length);
    const means = Array.from(reduce(proportions, { mean: true }));
    const sds = means.map((mean, j) => Math.sqrt(proportions.column(j).reduce((a, v) => a + (v - mean) ** 2, 0) / (numReplicates - 1)));
    const byName = (values) => Object.fromEntries(result.features.map((name, j) => [name, values[j]]));
    return {
      features: result.features,
      proportions,
      mean: byName(means),
      sd: byName(sds),
      figure: (given = {}) =>
        new Figure([
          coreFigure("var_importance", {
            features: result.features, mean: Float64Array.from(means), sd: Float64Array.from(sds), num_replicates: numReplicates,
            num_plot: given.numVarPlot ?? result.features.length,
          }),
        ]),
    };
  }

  async function interactionInvestigator(x, y, options = {}) {
    const { numReplicates = 5, numTrees = 20, ...rest } = options;
    if (!(numReplicates >= 2)) throw invalid("numReplicates must be at least 2");
    let result;
    if (isOrdinal(options)) {
      const { features, entries } = await ordinalFunction(x, y, { ...rest, numTrees }, [], "replicate_interactions", { num_replicates: numReplicates });
      result = { features, ...results(entries) };
    } else {
      const p = problem(x, y, { ...rest, numTrees }, ORDINAL_OPTIONS);
      result = await run(options, (report) => core.replicate_interactions(...p.args, report, numReplicates));
    }
    const size = result.features.length;
    return {
      features: result.features,
      mean: new Matrix(result.mean, size, size),
      sd: new Matrix(result.sd, size, size),
      numReplicates,
      figure: (given = {}) =>
        new Figure([
          coreFigure("interactions", { features: result.features, mean: result.mean, sd: result.sd, num_replicates: numReplicates, num_plot: given.numVarPlot ?? 50 }),
        ]),
    };
  }

  async function rmseByNumTrees(x, y, numTrees = [5, 10, 20, 30, 40, 50, 100, 150, 200], options = {}) {
    const { numReplicates = 4, inSample = false, holdoutShare = 0.3, ...rest } = options;
    const p = problem(x, y, { ...rest, classification: false });
    const counts = Int32Array.from(numTrees);
    const rmses = await run(options, (report) => core.rmse_by_num_trees(...p.args, report, counts, numReplicates, inSample, holdoutShare));
    return {
      treeCounts: Array.from(counts),
      rmses: new Matrix(rmses, numReplicates, counts.length),
      inSample,
      figure: () => new Figure([coreFigure("rmse_by_num_trees", { tree_counts: counts, rmses, num_replicates: numReplicates, in_sample: inSample })]),
    };
  }

  async function varSelectionByPermute(x, y, options = {}) {
    const { numReplicates = 10, numPermutations = 100, numTrees = 20, alpha = 0.05, model = {}, ...call } = options;
    for (const name of Object.keys(call)) {
      if (!CALL_OPTIONS.includes(name)) throw new TypeError(`there is no option ${name} here: the options of the models go into "model"`);
    }
    if (options.verbose) warn(guardedCore(() => core.permutations_warning(numPermutations, alpha)));
    let result;
    if (isOrdinal({ ...model, ...call })) {
      const args = { num_replicates: numReplicates, num_permutations: numPermutations, num_trees: numTrees, alpha };
      const { features, entries } = await ordinalFunction(x, y, { ...model, ...call }, [], "select_variables", args);
      const r = results(entries);
      result = { features, ...r, chosen: [r.local, r.global_max, r.global_se].map((rule) => Int32Array.from(rule)), global_max_cutoff: r.global_max_cutoff[0] };
    } else {
      const p = problem(x, y, { ...model, ...call }, ORDINAL_OPTIONS);
      result = await run(options, (report) => core.select_variables(...p.args, report, numReplicates, numPermutations, numTrees, alpha));
    }
    const chosen = result.chosen.map((rule) => Array.from(rule, (j) => result.features[j]));
    const byName = (values) => Object.fromEntries(result.features.map((name, j) => [name, values[j]]));
    const a = {
      features: result.features, inclusion: result.inclusion, local: result.chosen[0], global_max: result.chosen[1], global_se: result.chosen[2],
      local_cutoff: result.local_cutoff, global_max_cutoff: result.global_max_cutoff, global_se_cutoff: result.global_se_cutoff,
    };
    return {
      inclusionProportions: byName(result.inclusion),
      local: chosen[0],
      globalMax: chosen[1],
      globalSe: chosen[2],
      localCutoffs: byName(result.local_cutoff),
      globalMaxCutoff: result.global_max_cutoff,
      globalSeCutoffs: byName(result.global_se_cutoff),
      figure: (given = {}) => new Figure([coreFigure("variable_selection", { ...a, num_plot: given.numVarPlot ?? result.features.length })]),
    };
  }

  // R's var_selection_by_permute_cv(): which rule of varSelectionByPermute() selects the features that predict best out of fold, and what it selects from all rows
  async function varSelectionByPermuteCv(x, y, options = {}) {
    const {
      kFolds = 5, foldsVec = null, numReplicates = 5, numPermutations = 100, numTrees = 20, alpha = 0.05, numTreesFinal = 50, probRuleClass = 0.5, model = {}, ...call
    } = options;
    for (const name of Object.keys(call)) {
      if (!CALL_OPTIONS.includes(name)) throw new TypeError(`there is no option ${name} here: the options of the models go into "model"`);
    }
    if (options.verbose) warn(guardedCore(() => core.permutations_warning(numPermutations, alpha)));
    const selection = {
      folds: foldsOf(foldsVec, kFolds), num_folds: kFolds, num_replicates: numReplicates, num_permutations: numPermutations, num_trees: numTrees, alpha,
      num_trees_final: numTreesFinal, prob_rule: probRuleClass,
    };
    let features, entries;
    if (isOrdinal({ ...model, ...call })) {
      ({ features, entries } = await ordinalFunction(x, y, { ...model, ...call }, [], "select_variables_cv", selection));
    } else {
      const p = problem(x, y, { ...model, ...call }, ORDINAL_OPTIONS);
      ({ features, results: entries } = await run(options, (report) => core.select_variables_cv(...p.args, report, selection)));
    }
    const [given, r] = withoutFolds(entries);
    const byRule = (f) => Object.fromEntries(RULES.map((rule, m) => [rule, f(m)]));
    return {
      bestMethod: RULES[r.best_method[0]],
      importantVarsCv: Array.from(r.important_vars_cv, (j) => features[j]),
      errorByMethod: byRule((m) => r.error_by_method.column(m)),
      folds: given,
      inclusionProportions: Object.fromEntries(features.map((name, j) => [name, r.inclusion[j]])),
      selected: byRule((m) => features.filter((_, j) => r.chosen.get(j, m) === 1)),
    };
  }

  return {
    BartError, Matrix, BartMachine, Figure, plots, defaultOptions, engineVersion: () => core.engine_version, bartMachineBuildInfo, setBartMachineGpu,
    bartMachineGpuStatus, bartMachineGpuDevices, bartMachine, bartMachineLoad, fromBytes, kFoldCv,
    bartMachineCV, varSelectionByPermuteCv,
    covImportanceTest, varSelectionByPermute, investigateVarImportance, interactionInvestigator, rmseByNumTrees, WrapperModel, CausalModel, SurvivalModel, RecurrentModel, HurdleModel, CountModel,
    bartMachineCausal, bartMachineSurvival, bartMachineCompetingRisks, bartMachineRecurrent, bartMachineHurdle, bartMachineCount, MulticlassModel, bartMachineMulticlass,
    regressionErrors, classificationErrors, predictBartMachineArr, bartMachineArr, ConvergenceDiagnostics, ModelCheck, olsResiduals, linearityTest, dummifyData,
    ExtendedModel, bartMachineExtended, bartMachineOrdinal, BcfModel, bartMachineBcf, BartMachineBuild,
    // internal, not part of the API: the engine's sums and means, for the tests and the vignette (as Python's bartmachine._core.reduce)
    [INTERNAL]: { reduce },
  };
}
