// What does not need a running server: reading data, and the calculations that the engine does not do. ../../test_server.py tests the tools.
import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { after, test } from "node:test";
import { inflateSync } from "node:zlib";

import { forJson, isMissing, isText, tableOf, writeCsv } from "../lib/data.js";
import bm from "../lib/engine.js";
import { pngOf } from "../lib/png.js";
import { Server } from "../lib/server.js";
import { multiclassErrors, shuffledFolds } from "../lib/tools.js";

const shared = (name) => JSON.parse(readFileSync(new URL(`../../${name}`, import.meta.url), "utf8"));
const folder = mkdtempSync(join(tmpdir(), "bartmachine-mcp-"));
after(() => rmSync(folder, { recursive: true }));

for (const c of shared("csv_cases.json")) {
  test(`CSV: ${c.what}`, () => {
    const path = join(folder, "data.csv");
    writeFileSync(path, c.csv);
    if (c.error) return assert.throws(() => tableOf(undefined, path), { message: new RegExp(c.error) });
    const table = tableOf(undefined, path);
    assert.deepEqual(Object.fromEntries([...table].map(([name, column]) => [name, column.map((v) => (isMissing(v) ? null : v))])), c.columns);
    assert.deepEqual([...table].filter(([, column]) => isText(column)).map(([name]) => name), c.text);
  });
}

test("a written table reads back", () => {
  const path = join(folder, "out.csv");
  writeCsv(path, [{ a: 'x, "y"', b: 0.1 }, { a: "z", b: NaN }]);
  assert.deepEqual([...tableOf(undefined, path)], [["a", ['x, "y"', "z"]], ["b", [0.1, NaN]]]);
});

test("inline data", () => {
  assert.deepEqual(tableOf([{ x: 1, f: true }, { x: null, f: false }, { g: "a" }]).get("f"), ["TRUE", "FALSE", null]);
  assert.deepEqual(tableOf({ x: [1, "b"] }).get("x"), ["1", "b"]);
  for (const bad of [[1, 2], { x: [1, 2], y: [1] }, [{ x: [1] }], []]) assert.throws(() => tableOf(bad));
});

test("answers have 8 digits and no infinities", () => {
  assert.deepEqual(forJson({ x: Float64Array.of(1 / 3, Infinity, 2), n: 3 }), { x: [0.33333333, null, 2], n: 3 });
});

test("the errors of classes are the engine's", async () => {
  const labels = ["a", "b", "c"], codes = Array.from({ length: 40 }, (_, i) => i % 3);
  const x = codes.map((_, i) => [(i * 7 % 40) / 40, (i * 11 % 40) / 40]), y = codes.map((c) => labels[c]);
  const model = await bm.bartMachine(x, y, { numTrees: 5, numBurnIn: 10, numSamples: 20, seed: 1, numChains: 1 });
  const p = await model.predict(x), engine = model.errors(y, p), ours = multiclassErrors(labels, codes, p.toArrays());
  for (const [name, ofEngine] of [["misclassification_error", "misclassified"], ["brier_score", "brier"], ["log_loss", "log_loss"]]) {
    const wanted = (engine[ofEngine].data ?? engine[ofEngine])[0];
    assert.ok(Math.abs(ours[name] - wanted) < 1e-12, `${name}: ${ours[name]} and ${wanted}`);
  }
});

test("the folds are those of the Python server", () => {
  assert.deepEqual(shuffledFolds(Array.from({ length: 12 }, (_, i) => i % 3), 4, 1), shared("folds_case.json"));
});

test("a PNG file of pixels", () => {
  const png = pngOf({ data: Uint8Array.of(1, 2, 3, 255, 4, 5, 6, 255), width: 1, height: 2 });
  assert.equal(png.subarray(1, 4).toString("latin1"), "PNG");
  assert.deepEqual([png.readUInt32BE(16), png.readUInt32BE(20)], [1, 2]);
  assert.deepEqual([...inflateSync(png.subarray(41, 41 + png.readUInt32BE(33)))], [0, 1, 2, 3, 255, 0, 4, 5, 6, 255]);
  assert.equal(png.subarray(-12).toString("hex"), "0000000049454e44ae426082"); // the end of every PNG file, with its checksum
});

test("a plot that fails is a tool error", async () => {
  const server = new Server();
  const call = async (name, args) => (await server.handle({ jsonrpc: "2.0", id: 1, method: "tools/call", params: { name, arguments: args } })).result;
  const data = Array.from({ length: 40 }, (_, i) => ({ x: i / 40, y: i % 7 })), ask = { model_id: "m1", predictor: "x" };
  assert.ok(!(await call("fit_model", { data, response: "y", num_trees: 5, num_burn_in: 10, num_samples: 20 })).isError);
  assert.deepEqual((await call("partial_dependence", { ...ask, plot: true })).content.map((c) => c.type), ["text", "image"]);
  const { pixels } = bm.Figure.prototype, { error } = console;
  bm.Figure.prototype.pixels = () => { throw new Error("no picture"); };
  console.error = () => {};
  try {
    const result = await call("partial_dependence", { ...ask, plot: true });
    assert.ok(result.isError && result.content.length === 1 && result.content[0].text.includes("no picture"));
    assert.ok(!(await call("partial_dependence", ask)).isError);
  } finally {
    bm.Figure.prototype.pixels = pixels;
    console.error = error;
  }
});
