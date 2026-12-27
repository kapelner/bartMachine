// Convergence diagnostics, the linearity test, the early stop of permutation tests, the nodes and the model matrix, against the references R wrote in
// bindings/reference (make_convergence_reference.R, make_nodes_reference.R): numbers exactly (NaN equal to NaN), texts line for line. For the addon
// and for WebAssembly: diagnosticsSuite(name, api, what differs)
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { FOLDER, THREADS, reference } from "./helper.js";

// name, then its numbers (nan: NA), a line per result
export function valuesFile(path) {
  return Object.fromEntries(
    readFileSync(path, "utf8").trimEnd().split("\n").map((line) => {
      const [name, ...numbers] = line.split(" ");
      return [name, numbers.map(Number)];
    }),
  );
}

// the numbers of a Float64Array, Matrix or array (column-major) equal the expected ones, NaN equal to NaN
export function same(actual, expected, what) {
  const values = Array.from(actual?.data ?? actual);
  const equal = values.length === expected.length && values.every((a, i) => a === expected[i] || (Number.isNaN(a) && Number.isNaN(expected[i])));
  assert.ok(equal, `${what}: ${values.slice(0, 5)}... is not ${expected.slice(0, 5)}... (${values.length} and ${expected.length} numbers)`);
}

export function sameResults(diagnostics, expected) {
  assert.deepEqual(Object.keys(diagnostics.results), Object.keys(expected));
  for (const [name, numbers] of Object.entries(expected)) {
    // R's (and the reference's) indexes are from 1, the package's from 0 (NaN stays NaN)
    const wanted = ["row", "rows", "chains_f"].includes(name) ? numbers.map((v) => v - 1) : numbers;
    same(diagnostics.results[name], wanted, name);
  }
}

export const first = (x, k) => Object.fromEntries(Object.entries(x).map(([name, values]) => [name, values.slice(0, k)]));

const rejects = (promise, pattern) =>
  assert.rejects(promise, (e) => {
    assert.match(e.message, pattern);
    assert.equal(e.code, "INVALID", e.message);
    return true;
  });

export function diagnosticsSuite(name, bart, { threaded }) {
  describe(`${name}: convergence diagnostics (R's bart_machine_convergence_diagnostics() and its print())`, () => {
    for (const kind of ["regression", "classification"]) {
      const ref = reference(kind);
      const at = (file) => join(FOLDER, kind, file);
      const text = (file) => readFileSync(at(file), "utf8");
      test(`those of ${kind} are R's`, async () => {
        const model = await bart.bartMachine(ref.x, ref.y, { ...ref.options, numThreads: THREADS });
        const diagnostics = await model.bartMachineConvergenceDiagnostics(ref.x, { numThreads: THREADS });
        assert.ok(diagnostics instanceof bart.ConvergenceDiagnostics);
        sameResults(diagnostics, valuesFile(at("convergence_fit_values.txt")));
        assert.equal(diagnostics.text(10), text("convergence_fit.txt"));
        assert.equal(String(diagnostics), text("convergence_fit.txt"));
        assert.equal(`${diagnostics}`, diagnostics.text());
        const loaded = await bart.fromBytes(new Uint8Array(ref.bytes)).bartMachineConvergenceDiagnostics();
        sameResults(loaded, valuesFile(at("convergence_loaded_values.txt")));
        assert.equal(loaded.toString(), text("convergence_loaded.txt"));
        if (!ref.classification) {
          const rows = await model.bartMachineConvergenceDiagnostics(ref.x, {
            rows: [4, 0, 59, 21, 36], rhatThreshold: 1.05, gewekeFrac1: 0.2, gewekeFrac2: 0.4, gewekeZThreshold: 1, numThreads: 1,
          });
          sameResults(rows, valuesFile(at("convergence_rows_values.txt")));
          assert.equal(rows.text(1), text("convergence_rows.txt"));
          // indexes from 0: the rows asked for, the first row of f(x) and the chains; the text keeps R's numbers from 1
          assert.deepEqual(Array.from(rows.results.rows), [4, 0, 59, 21, 36]);
          assert.equal(rows.results.row[Array.from(rows.results.quantity).indexOf(3)], 4);
          assert.equal(Math.min(...rows.results.chains_f), 0);
          await rejects(model.bartMachineConvergenceDiagnostics(ref.x, { rows: [ref.y.length] }), /between 0 and/);
          await rejects(model.bartMachineConvergenceDiagnostics(ref.x, { rows: [-1] }), /between 0 and/);
          const uneven = await bart.bartMachine(ref.x, ref.y, { ...ref.options, numChains: 3, thin: 2, dispersedStarts: true, numThreads: 2 });
          const seven = await uneven.bartMachineConvergenceDiagnostics(ref.x, { numRows: 7, numThreads: 1 });
          sameResults(seven, valuesFile(at("convergence_uneven_values.txt")));
          assert.equal(String(seven), text("convergence_uneven.txt"));
        }
      });
    }

    test("refusals", async () => {
      const loaded = bart.fromBytes(new Uint8Array(reference("regression").bytes));
      await rejects(loaded.bartMachineConvergenceDiagnostics(null, { rows: [1] }), /training data/);
      await rejects(loaded.bartMachineConvergenceDiagnostics(null, { numRows: 5 }), /training data/);
      await rejects(loaded.bartMachineConvergenceDiagnostics(null, { gewekeFrac1: 0.6 }), /geweke/);
      await rejects(loaded.bartMachineConvergenceDiagnostics(null, { rhatThreshold: 0.99 }), /rhat_threshold/);
      await rejects(loaded.bartMachineConvergenceDiagnostics(null, { rows: [1.5] }), /whole numbers/);
      const diagnostics = await loaded.bartMachineConvergenceDiagnostics();
      assert.throws(() => diagnostics.text(-1), /maxRowsShown/);
    });
  });

  describe(`${name}: the nodes, the model matrix, the linearity test and the early stop`, () => {
    for (const kind of ["regression", "classification"]) {
      const ref = reference(kind);
      const expected = valuesFile(join(FOLDER, "nodes", `${kind}.txt`));

      test(`the residuals and the model matrix of ${kind} are R's`, () => {
        same(bart.olsResiduals(ref.x, ref.y), expected.ols_residuals, "ols_residuals");
        const { matrix, features } = bart.dummifyData(ref.x);
        assert.deepEqual(features, ["x1", "x2", "group_blue", "group_green", "group_red"]);
        assert.deepEqual([matrix.rows, matrix.columns], [ref.y.length, 5]);
        same(matrix, expected.model_matrix, "model_matrix");
        assert.throws(() => bart.olsResiduals(ref.x, ref.y.slice(1)), /rows and the response/);
      });

      test(`the nodes of ${kind} are R's`, async () => {
        const model = await bart.bartMachine(ref.x, ref.y, { ...ref.options, keepLeafYAvg: true, numThreads: THREADS });
        // the averages of the leaves are kept in memory only, and no draw changes
        assert.ok(Buffer.from(model.toBytes()).equals(ref.bytes));
        assert.deepEqual(Array.from(await model.predict(ref.x)), ref.predictions.mean);
        const fresh = first(ref.x, 9);
        for (const numThreads of [1, 3]) {
          const weights = await model.getProjectionWeights(ref.x, fresh, { numThreads });
          assert.deepEqual([weights.rows, weights.columns], [9, ref.y.length]);
          same(weights, expected.projection_weights, `projection_weights with ${numThreads} threads`);
        }
        const n = ref.y.length, S = model.numSamples, M = model.numTrees;
        const sameLeaf = await model.nodePredictionTrainingDataIndices(ref.x, fresh);
        assert.ok(sameLeaf.data instanceof Uint8Array);
        assert.deepEqual(sameLeaf.dims, [9, S, M, n]);
        const at = (s, g, m, i) => sameLeaf.data[s + 9 * (g + S * (m + M * i))];
        const counts = [];
        for (let m = 0; m < M; m++) for (let g = 0; g < S; g++) for (let s = 0; s < 9; s++) {
          let sum = 0;
          for (let i = 0; i < n; i++) sum += at(s, g, m, i);
          counts[s + 9 * (g + S * m)] = sum;
        }
        same(counts, expected.same_leaf_counts, "same_leaf_counts");
        const firstTwo = [];
        for (let i = 0; i < n; i++) for (let m = 0; m < M; m++) for (let g = 0; g < 2; g++) for (let s = 0; s < 9; s++) {
          firstTwo[s + 9 * (g + 2 * (m + M * i))] = at(s, g, m, i);
        }
        same(firstTwo, expected.same_leaf_samples_1_2, "same_leaf_samples_1_2");
        // the leaves of the rows, which are the same where sameLeaf says so
        const leaves = await model.leaves(ref.x);
        assert.ok(leaves.data instanceof Int32Array);
        assert.deepEqual(leaves.dims, [n, S, M]);
        const leaf = (r, g, m) => leaves.data[r + n * (g + S * m)];
        const all = await model.nodePredictionTrainingDataIndices(ref.x);
        assert.deepEqual(all.dims, [n, S, M, n]);
        let wrong = 0;
        for (let i = 0; i < n; i++) for (let m = 0; m < M; m++) for (let g = 0; g < S; g++) {
          for (let s = 0; s < n; s++) {
            const together = leaf(s, g, m) === leaf(i, g, m) ? 1 : 0;
            if (s < 9 && at(s, g, m, i) !== together) wrong++;
            if (all.data[s + n * (g + S * (m + M * i))] !== together) wrong++;
          }
        }
        assert.equal(wrong, 0, "sameLeaf is where the leaves are the same");
        // numbered from 0: the first tree, the root, the leaves and the split features
        const firstTree = await model.extractRawNodeData(0);
        assert.deepEqual([firstTree.tree[0], firstTree.node[0], firstTree.depth[0], leaves.data.reduce((a, b) => Math.min(a, b))], [0, 0, 0, 0]);
        firstTree.split_feature.forEach((f, i) => {
          assert.ok(firstTree.is_leaf[i] === 1 ? Number.isNaN(f) : f >= 0 && f < model.features.length, "split_feature from 0, NaN for a leaf");
        });
        for (const sample of [1, 40]) { // the reference's samples are R's, from 1; its tree, node, left and split_feature are from 0 as here
          const table = await model.extractRawNodeData(sample - 1, ref.x);
          const prefix = `nodes_${sample}.`;
          const names = Object.keys(expected).filter((key) => key.startsWith(prefix)).map((key) => key.slice(prefix.length));
          assert.deepEqual(Object.keys(table), names);
          for (const column of names) same(table[column], expected[prefix + column], prefix + column);
        }
        const without = await model.extractRawNodeData(39);
        assert.ok(without.num_records.every(Number.isNaN) && without.posterior_variance.every(Number.isNaN));
        same(without.leaf_value, expected["nodes_40.leaf_value"], "leaf_value without the training data");
        const loaded = bart.fromBytes(new Uint8Array(ref.bytes));
        const table = await loaded.extractRawNodeData(39, ref.x);
        same(table.num_records, expected["nodes_40.num_records"], "num_records of the loaded model");
        same(table.leaf_value, expected["nodes_40.leaf_value"], "leaf_value of the loaded model");
        same(await loaded.getProjectionWeights(ref.x, fresh), expected.projection_weights, "projection_weights of the loaded model");
        // refusals
        await rejects(model.nodePredictionTrainingDataIndices(first(ref.x, 10)), /./); // not the training data
        await rejects(model.extractRawNodeData(model.numSamples), /./);
        await rejects(model.extractRawNodeData(0.5), /whole number/);
      });
    }

    test("the early stop of a permutation test is R's", async () => {
      const ref = reference("regression");
      const expected = valuesFile(join(FOLDER, "nodes", "regression.txt"));
      const options = { ...ref.options, keepLeafYAvg: true, covariates: "x2", numPermutations: 19 };
      for (const numThreads of threaded ? [1, 3] : [1]) {
        const result = await bart.covImportanceTest(ref.x, ref.y, { ...options, stopAlpha: 0.2, numThreads });
        assert.deepEqual([result.fit, result.pValue], [expected["permutation.fit"][0], expected["permutation.p_value"][0]]);
        assert.deepEqual(Array.from(result.permutedFits), expected["permutation.permuted_fits"]);
      }
      const everything = await bart.covImportanceTest(ref.x, ref.y, { ...options, numThreads: 2 });
      assert.equal(everything.permutedFits.length, 19);
      await rejects(bart.covImportanceTest(ref.x, ref.y, { ...options, stopAlpha: 1.5 }), /stop_alpha/);
    });

    test("the linearity test is R's", async () => {
      const [header, ...lines] = readFileSync(join(FOLDER, "wrappers", "data.csv"), "utf8").trimEnd().split("\n").map((line) => line.split(","));
      const column = (name) => lines.map((row) => row[header.indexOf(name)]);
      const x = { x1: column("x1").map(Number), x2: column("x2").map(Number), g: column("g") };
      const y = column("end_time").map(Number);
      const expected = valuesFile(join(FOLDER, "nodes", "linearity.txt"));
      same(bart.olsResiduals(x, y), expected.ols_residuals, "ols_residuals");
      for (const numThreads of threaded ? [1, 4] : [1]) {
        const result = await bart.linearityTest(x, y, {
          numPermutations: 19, stopAlpha: 0.2, numThreads, numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 11,
        });
        assert.ok(result.permutedFits.length < 19);
        assert.deepEqual([result.fit, result.pValue], [expected["permutation.fit"][0], expected["permutation.p_value"][0]]);
        assert.deepEqual(Array.from(result.permutedFits), expected["permutation.permuted_fits"]);
      }
      await assert.rejects(bart.linearityTest(x, y, { covariates: "x1" }), TypeError);
    });
  });
}
