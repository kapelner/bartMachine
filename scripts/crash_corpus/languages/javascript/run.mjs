// The crash corpus in JavaScript: runs the cases and writes what the package makes of them (../README.md has the format, ../python/run.py is the template).
//
//     node run.mjs CORPUS_DIR RESULTS_FILE [FIRST_CASE]
import { createHash } from "node:crypto";
import { mkdtempSync, openSync, readFileSync, rmSync, writeSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import * as bart from "../../../../javascript/lib/node.js";

const [corpus, resultsFile, first = "0"] = process.argv.slice(2);
const out = openSync(resultsFile, "a");
const say = (...fields) => writeSync(out, fields.map((f) => String(f).replace(/[\t\n\r]/g, " ")).join("\t") + "\n"); // not buffered: a crash loses nothing
const read = (path) => readFileSync(path, "utf8").split("\n").slice(0, -1).map((line) => line.split("\t"));
const number = (text) => (text === "Inf" ? Infinity : text === "-Inf" ? -Infinity : Number(text)); // NaN is a missing value
const camel = (name) => name.replace(/_([a-z])/g, (_, c) => c.toUpperCase());

// The columns (a Map, which keeps their order) from the line after the head, until a line that is none
function readTable(lines, at) {
  const columns = new Map();
  for (; lines[at][0] === "number" || lines[at][0] === "factor"; at++) {
    const [kind, name, ...values] = lines[at];
    if (kind === "number") columns.set(name, values.map(number));
    else {
      const k = Number(values[0]), levels = values.slice(1, 1 + k);
      columns.set(name, values.slice(1 + k).map((c) => (c === "-1" ? null : levels[c])));
    }
  }
  return [columns, at];
}

function* cases() {
  const lines = read(join(corpus, "cases.txt"));
  for (let at = 0; at < lines.length; at++) {
    const [, id, dataset, model, name] = lines[at++];
    const c = { id, dataset, model, function: name, arguments: {}, classes: {} };
    while (lines[at][0] !== "end") {
      const [kind, name, ...values] = lines[at++];
      if (kind === "training" || kind === "odd") [c[kind], at] = readTable(lines, at);
      else if (kind === "rows") c.rows = [name, ...values].map(Number);
      else if (kind === "events" || kind === "groups") {
        const lists = lines.slice(at, (at += Number(values[0]))).map((line) => line.slice(1));
        c.arguments[name] = kind === "groups" ? lists : lists.map((times) => times.filter((v) => v !== "").map(number));
      } else if (kind === "classes") {
        const k = Number(values[0]);
        c.classes[name] = values.slice(1, 1 + k);
        c.arguments[name] = values.slice(1 + k).map((code) => c.classes[name][code]);
      } else {
        const convert = { real: number, integer: Number, flag: (v) => v === "1", text: String }[kind.replace(/s$/, "")];
        c.arguments[name] = kind.endsWith("s") || values.length > 1 ? values.map((v) => convert(v)) : convert(values[0]);
      }
    }
    yield c;
  }
}

const FUNCTIONS = { bart_machine: "bartMachine", bart_machine_cv: "bartMachineCV" }; // the others: in camel case
const FIRST_ARGUMENTS = { bart_machine_causal: ["treatment", "y"], bart_machine_bcf: ["treatment", "y"], bart_machine_survival: ["time", "event"],
  bart_machine_competing_risks: ["time", "event"], bart_machine_recurrent: ["event_times", "end_time"], bart_machine_ordinal: ["y", "levels"] };

async function fit(c, x, numThreads) {
  const a = { ...c.arguments };
  if (a.nu_cvs) {
    a.nu_q_cvs = a.nu_cvs.map((nu, i) => [nu, a.q_cvs[i]]);
    a.k_folds = 2;
    delete a.nu_cvs;
    delete a.q_cvs;
  }
  if (c.classes.y && c.function === "bart_machine") a.positive_class = c.classes.y[0]; // R predicts the probability of the first level
  if (c.function === "bart_machine_ordinal") a.levels = c.classes.y;
  const given = (FIRST_ARGUMENTS[c.function] ?? ["y"]).map((name) => {
    const value = a[name];
    delete a[name];
    return value;
  });
  const options = Object.fromEntries(Object.entries(a).map(([name, value]) => [camel(name), value]));
  const m = await bart[FUNCTIONS[c.function] ?? camel(c.function)](x, ...given, { ...options, numThreads });
  return c.function === "bart_machine_cv" ? m.model : m;
}

const WANTED = { bart_machine_extended: ["mean", "lower", "upper", "prediction_lower", "prediction_upper"], bart_machine_ordinal: ["class_probs"],
  bart_machine_count: ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero"], bart_machine_hurdle: ["mean", "lower", "upper", "pi_lower", "pi_upper"],
  bart_machine_survival: ["survival_mean", "survival_lower", "survival_upper"], bart_machine_competing_risks: ["survival_mean", "incidence_mean"],
  bart_machine_recurrent: ["expected_mean"], bart_machine_causal: ["cate_mean", "mu_0", "mu_1"], bart_machine_bcf: ["cate_mean", "cate_lower", "cate_upper"] };

async function predictions(c, m, x) {
  const f = c.function, a = c.arguments;
  if (f === "bart_machine" || f === "bart_machine_cv") {
    const mean = await m.predict(x), ci = await m.calcCredibleIntervals(x);
    const r = { mean, lower: ci.column(0), upper: ci.column(1) };
    if (!m.classification) {
      const pi = await m.calcPredictionIntervals(x);
      [r.prediction_lower, r.prediction_upper] = [pi.column(0), pi.column(1)];
    }
    return r;
  }
  if (f === "bart_machine_multiclass") return { mean: (await m.predict(x)).toArrays().flat() };
  const r = await (f === "bart_machine_recurrent" ? m.predict(x, c.rows.map((i) => a.event_times[i]), c.rows.map((i) => a.end_time[i]))
    : f === "bart_machine_bcf" ? m.bcfEffects(x) : f === "bart_machine_count" ? m.predict(x, { exposure: 1 }) : m.predict(x));
  const picked = WANTED[f].filter((name) => name in r).map((name) => [name, r[name]]);
  // matrices row by row; those of survival are times x rows (x events), whose columns are what is asked for
  const byColumn = f === "bart_machine_survival" || f === "bart_machine_competing_risks";
  return Object.fromEntries(picked.map(([name, v]) => [name, v instanceof bart.Matrix ? (byColumn ? v.data : v.toArrays().flat()) : v]));
}

// Errors of JavaScript itself, not of the package (which throws BartError, and TypeError with a text of its own), or an argument that the function does not know
const internal = (e) => !(e instanceof Error) || e instanceof RangeError || e instanceof ReferenceError || e instanceof SyntaxError
  || (e instanceof TypeError && /^Cannot |undefined|is not (a function|iterable|a constructor|an option of)|^there is no option /.test(e.message));

async function attempt(what, action) {
  try {
    return (await action()) ?? true;
  } catch (e) { // a crash ends the process
    say(what, internal(e) ? "error" : "refused", internal(e) ? e : e.message);
    return null;
  }
}

async function saved(m, what) {
  const folder = mkdtempSync(join(tmpdir(), "corpus-"));
  try {
    const path = join(folder, "m.bart");
    await m.bartMachineSave(path);
    say(what, "sha256", createHash("sha256").update(readFileSync(path)).digest("hex"));
    return await bart.bartMachineLoad(path);
  } finally {
    rmSync(folder, { recursive: true });
  }
}

async function writePredictions(what, c, m, x) {
  for (const [name, values] of Object.entries(await predictions(c, m, x))) say(what, name, ...Array.from(values, (v) => String(v).replace("Infinity", "Inf")));
}

const tables = new Map();
for (const c of cases()) {
  if (Number(c.id) < Number(first)) continue;
  say("case", c.id, c.dataset, c.model);
  if (!tables.has(c.dataset)) tables.set(c.dataset, readTable(read(join(corpus, "data", `${c.dataset}.txt`)), 1)[0]);
  const x = tables.get(c.dataset);
  const m = await attempt("fit", () => fit(c, x, 2)); // of a cross-validation, its model
  if (m !== null) {
    say("fit", "ok");
    for (const what of ["training", "odd"]) await attempt(what, () => writePredictions(what, c, m, c[what]));
    if (!("factor_orders" in c.arguments)) { // no language can write a model with them
      const loaded = await attempt("saved", () => saved(m, "saved"));
      if (loaded !== null) await attempt("loaded", () => writePredictions("loaded", c, loaded, c.training));
      const again = await attempt("threads", () => fit(c, x, 1));
      if (again !== null) await attempt("threads", () => saved(again, "threads"));
    }
    if (x.size > 1 && (await attempt("lacking", () => predictions(c, m, new Map([...c.training].slice(1))))) !== null) say("lacking", "ok");
    if ((await attempt("text", () => m.summary())) !== null) say("text", "ok");
  }
  say("end");
}
say("finished");
