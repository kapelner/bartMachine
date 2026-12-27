// The data of the tools: tables from inline JSON or CSV files, read as the R server reads them, and numbers for the answers.
//
// A table is a Map of columns; a column is an array of numbers (NaN: missing) or of texts (null: missing). Booleans become the texts FALSE and TRUE, as in
// the factors that R makes of them, so that model files mean the same in every server. (The same as mcp/python/src/bartmachine_mcp/data.py.)
import { readFileSync, statSync, writeFileSync } from "node:fs";

/** An error whose message tells the caller of a tool what to change */
export class ToolError extends Error {}

const NUMBER = /^([+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?|[+-]?Inf|NaN)$/;
const LOGICAL = new Map([["T", "TRUE"], ["TRUE", "TRUE"], ["true", "TRUE"], ["True", "TRUE"], ["F", "FALSE"], ["FALSE", "FALSE"], ["false", "FALSE"], ["False", "FALSE"]]);

export const text = (value) => (typeof value === "boolean" ? (value ? "TRUE" : "FALSE") : String(value));
export const isMissing = (value) => value === null || value === undefined || Number.isNaN(value);
export const isText = (column) => column.some((v) => typeof v === "string");
export const isFile = (path) => statSync(path, { throwIfNoEntry: false })?.isFile() ?? false;
export const numRows = (table) => (table.size === 0 ? 0 : table.values().next().value.length);

// The order of the code points, which is that of the bytes in UTF-8 and not that of JavaScript's strings
export function byBytes(a, b) {
  const x = Array.from(a), y = Array.from(b);
  for (let i = 0; i < x.length && i < y.length; i++) {
    const d = x[i].codePointAt(0) - y[i].codePointAt(0);
    if (d !== 0) return d;
  }
  return x.length - y.length;
}

function jsonColumn(name, values) {
  const given = values.filter((v) => v !== null && v !== undefined);
  if (given.some((v) => !["string", "boolean", "number"].includes(typeof v))) {
    throw new ToolError(`column "${name}" must have only numbers, texts, booleans and null`);
  }
  if (given.some((v) => typeof v === "string") || (given.length > 0 && given.every((v) => typeof v === "boolean"))) {
    return values.map((v) => (isMissing(v) ? null : text(v)));
  }
  return values.map((v) => (isMissing(v) ? NaN : Number(v)));
}

const toNumber = (cell) => (cell.endsWith("Inf") ? (cell.startsWith("-") ? -Infinity : Infinity) : Number(cell));

// The type of a column as R's read.csv finds it: NA is missing, and so is an empty cell among numbers or logicals
function csvColumn(cells) {
  const trimmed = cells.map((c) => c.trim());
  const given = trimmed.filter((c) => c !== "" && c !== "NA");
  if (given.length > 0 && given.every((c) => LOGICAL.has(c))) return trimmed.map((c) => LOGICAL.get(c) ?? null);
  if (given.every((c) => NUMBER.test(c))) return trimmed.map((c) => (c === "" || c === "NA" ? NaN : toNumber(c)));
  return cells.map((c) => (c === "NA" ? null : c));
}

// The cells of a CSV file: quoted cells may hold commas, line ends and doubled quotes
function csvRows(content) {
  const rows = [];
  let row = [], cell = "", quoted = false, any = false; // any: something is on the line
  const endRow = () => {
    if (any) rows.push([...row, cell]);
    row = [];
    cell = "";
    any = false;
  };
  for (let i = 0; i < content.length; i++) {
    const c = content[i];
    if (quoted) {
      if (c !== '"') cell += c;
      else if (content[i + 1] === '"') {
        cell += '"';
        i++;
      } else quoted = false;
    } else if (c === '"' && cell === "") quoted = any = true;
    else if (c === ",") {
      row.push(cell);
      cell = "";
      any = true;
    } else if (c === "\n" || c === "\r") endRow();
    else {
      cell += c;
      any = true;
    }
  }
  endRow();
  return rows;
}

function readCsv(path, what) {
  if (!isFile(path)) throw new ToolError(`${what}_csv_path: no file at ${path}`);
  let content;
  try {
    content = new TextDecoder("utf-8", { fatal: true }).decode(readFileSync(path)); // it drops a byte order mark
  } catch (e) {
    if (e instanceof TypeError) throw new ToolError(`${what}_csv_path: ${path} is not a text file in UTF-8`);
    throw e;
  }
  const [names, ...rows] = csvRows(content);
  if (names === undefined) throw new ToolError(`${what}_csv_path: ${path} is empty`);
  if (new Set(names).size !== names.length) throw new ToolError(`${what}_csv_path: two columns of ${path} have the same name`);
  rows.forEach((row, i) => {
    if (row.length !== names.length) throw new ToolError(`${what}_csv_path: data row ${i + 1} of ${path} has ${row.length} cells and the header ${names.length}`);
  });
  return new Map(names.map((name, j) => [name, csvColumn(rows.map((row) => row[j]))]));
}

export function tableOf(data, path, what = "data") {
  let table;
  if (path !== undefined) table = readCsv(path, what);
  else if (Array.isArray(data)) {
    if (data.some((row) => row === null || typeof row !== "object" || Array.isArray(row))) {
      throw new ToolError(`${what}: the rows must be objects, such as {"x1": 1, "y": 2}`);
    }
    const names = new Set();
    for (const row of data) for (const name of Object.keys(row)) names.add(name);
    table = new Map([...names].map((name) => [name, jsonColumn(name, data.map((row) => (Object.hasOwn(row, name) ? row[name] : null)))]));
  } else if (data !== undefined) {
    const columns = Object.entries(data).map(([name, values]) => [name, Array.isArray(values) ? values : [values]]);
    if (new Set(columns.map(([, values]) => values.length)).size > 1) throw new ToolError(`${what}: the columns have different lengths`);
    table = new Map(columns.map(([name, values]) => [name, jsonColumn(name, values)]));
  } else throw new ToolError(`give the ${what}, either inline as "${what}" or as a file in "${what}_csv_path"`);
  if (numRows(table) === 0) throw new ToolError(`the ${what} have no rows`);
  return table;
}

export function columnOf(table, name, argument) {
  if (!table.has(name)) throw new ToolError(`${argument}: no column named "${name}"; the columns are ${[...table.keys()].join(", ")}`);
  return table.get(name);
}

/** A numeric column without missing values */
export function numbersOf(table, name, argument) {
  const column = columnOf(table, name, argument);
  if (column.some((v) => typeof v !== "number" || Number.isNaN(v))) {
    throw new ToolError(`${argument}: the column "${name}" must have numbers without missing values`);
  }
  return column;
}

/** The columns given, or every column but the ones used otherwise */
export function predictorsOf(table, names, used) {
  const wanted = names?.length ? names : [...table.keys()].filter((name) => !used.includes(name));
  const unknown = wanted.filter((name) => !table.has(name));
  if (unknown.length) throw new ToolError(`predictors: no column(s) ${unknown.join(", ")}`);
  const clash = wanted.filter((name) => used.includes(name));
  if (clash.length) throw new ToolError(`predictors: ${clash.join(", ")} is used otherwise in this model`);
  if (!wanted.length) throw new ToolError("predictors: no predictor columns are left");
  return new Map(wanted.map((name) => [name, table.get(name)]));
}

/** The columns of a model ([{ name, levels }]) in new data, and warnings about values it has not seen */
export function newPredictors(columns, table) {
  const lacking = columns.filter(({ name }) => !table.has(name)).map(({ name }) => name);
  if (lacking.length) throw new ToolError(`the data lack the predictor column(s) ${lacking.join(", ")} that the model was fit with`);
  const warnings = [];
  const X = new Map(columns.map(({ name, levels }) => {
    const values = table.get(name);
    if (levels === null) {
      if (isText(values)) throw new ToolError(`the column "${name}" must have numbers, as in the data the model was fit with`);
      return [name, values.map((v) => v ?? NaN)];
    }
    const texts = values.map((v) => (isMissing(v) ? null : text(v)));
    const unseen = [...new Set(texts.filter((v) => v !== null && !levels.includes(v)))].sort(byBytes);
    if (unseen.length) warnings.push(`column "${name}": the model has not seen the value(s) ${unseen.slice(0, 10).join(", ")}`);
    return [name, texts];
  }));
  return { X, warnings };
}

/** Event times per row: an array of arrays, or a column of times separated by ";" */
export function historiesOf(a, table) {
  let histories;
  if (a.event_times !== undefined) histories = a.event_times.map((h) => (Array.isArray(h) ? h : [h]));
  else if (a.event_times_column !== undefined) {
    histories = columnOf(table, a.event_times_column, "event_times_column").map((v) => (isMissing(v) ? [] : text(v).split(";").filter((t) => t.trim() !== "")));
  } else throw new ToolError('give each row\'s event times: "event_times" (an array of arrays, one per row) or "event_times_column" (times separated by ";")');
  if (histories.length !== numRows(table)) throw new ToolError(`event_times has ${histories.length} entries but the data have ${numRows(table)} rows`);
  const times = histories.map((h) => h.map((t) => (t === null ? NaN : Number(t))));
  if (times.some((h) => h.some(Number.isNaN))) throw new ToolError("event_times: every time must be a number");
  return times;
}

const csvCell = (v) => (isMissing(v) ? '""' : typeof v === "string" ? `"${v.replaceAll('"', '""')}"` : String(v));
export function writeCsv(path, rows) {
  writeFileSync(path, [Object.keys(rows[0]), ...rows.map(Object.values)].map((cells) => cells.map(csvCell).join(",") + "\n").join(""));
}

/** An answer with 8 significant digits, as the R server's, and null for what is not a finite number */
export function forJson(value) {
  if (typeof value === "number") return Number.isFinite(value) ? Number(value.toPrecision(8)) : null;
  if (ArrayBuffer.isView(value)) return Array.from(value, forJson);
  if (Array.isArray(value)) return value.map(forJson);
  if (value !== null && typeof value === "object") return Object.fromEntries(Object.entries(value).filter(([, v]) => v !== undefined).map(([k, v]) => [k, forJson(v)]));
  return value;
}
