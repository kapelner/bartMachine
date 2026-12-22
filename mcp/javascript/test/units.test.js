// What does not need a running server: reading data, and the calculations that the engine does not do. ../../test_server.py tests the tools.
import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { after, test } from "node:test";

import { forJson, isMissing, isText, tableOf, writeCsv } from "../lib/data.js";
import bm from "../lib/engine.js";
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
  const model = await bm.fit(x, y, { numTrees: 5, numBurnIn: 10, numSamples: 20, seed: 1, numChains: 1 });
  const p = await model.predict(x), engine = model.errors(y, p), ours = multiclassErrors(labels, codes, p.toArrays());
  for (const [name, ofEngine] of [["misclassification_error", "misclassified"], ["brier_score", "brier"], ["log_loss", "log_loss"]]) {
    const wanted = (engine[ofEngine].data ?? engine[ofEngine])[0];
    assert.ok(Math.abs(ours[name] - wanted) < 1e-12, `${name}: ${ours[name]} and ${wanted}`);
  }
});

test("the folds are those of the Python server", () => {
  assert.deepEqual(shuffledFolds(Array.from({ length: 12 }, (_, i) => i % 3), 4, 1), shared("folds_case.json"));
});
