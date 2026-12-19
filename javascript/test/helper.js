import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

// bindings/reference of the repository: the models that every language reproduces bit by bit
export const FOLDER = process.env.BARTMACHINE_REFERENCE ?? join(dirname(fileURLToPath(import.meta.url)), "..", "..", "bindings", "reference");
// what scripts/dev/compute_slot.sh allows on a shared machine
export const THREADS = Number(process.env.BARTMACHINE_THREADS ?? 2);

function read(path) {
  const [header, ...rows] = readFileSync(path, "utf8").trimEnd().split("\n").map((line) => line.split(","));
  return Object.fromEntries(header.map((name, j) => [name, rows.map((row) => (row[j] === "" ? null : row[j]))]));
}
const numbers = (values) => values.map((v) => (v === null ? null : Number(v)));

const camel = (name) => name.replace(/_([a-z])/g, (_, c) => c.toUpperCase());
// The engine's defaults (names in C), for the types of the values of options.txt
const BOOLEAN = new Set(["dispersedStarts", "changeAnyNode", "sparse", "useMissingData", "missingIndicators"]);
/** Values of options.txt (numbers) as the options take them: true or false where the engine's default is a boolean */
export const typed = (options) => Object.fromEntries(Object.entries(options).map(([k, v]) => [k, BOOLEAN.has(k) ? v === 1 : v]));

export function reference(kind) {
  const at = (file) => join(FOLDER, kind, file);
  const data = read(at("data.csv"));
  const settings = Object.fromEntries(readFileSync(at("options.txt"), "utf8").trim().split("\n").map((line) => line.split("=")).map(([k, v]) => [k, Number(v)]));
  const classification = settings.classification === 1;
  const { classification: _, ...rest } = settings;
  const options = typed(Object.fromEntries(Object.entries(rest).map(([k, v]) => [camel(k), v])));
  if (classification) options.classification = true;
  const table = (file) => Object.fromEntries(Object.entries(read(at(file))).map(([name, values]) => [name, numbers(values)]));
  return {
    kind,
    classification,
    options,
    x: { x1: numbers(data.x1), x2: numbers(data.x2), group: data.group },
    y: numbers(data.y),
    predictions: table("predictions.csv"),
    arrayPredictions: table("array_predictions.csv").mean,
    posteriorRow1: table("posterior_row1.csv").draw,
    sigsqs: classification ? [] : table("sigsqs.csv").sigsq,
    splitCounts: table("split_counts.csv"),
    path: at("model.bart"),
    bytes: readFileSync(at("model.bart")),
  };
}

export const SMALL = { numTrees: 10, numBurnIn: 20, numSamples: 40, numChains: 2, seed: 3, numThreads: THREADS };

// A small random generator, so that the data are the same in every run
let state = 1;
const uniform = () => {
  state = (Math.imul(state, 1103515245) + 12345) >>> 0;
  return state / 2 ** 32;
};
export const X = Array.from({ length: 80 }, () => [uniform(), uniform(), uniform()]);
export const Y = X.map((row) => 4 * row[0] + 0.3 * (uniform() - 0.5));
