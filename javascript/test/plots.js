// The figures: plotSuite(name, api), for the addon and for WebAssembly
import assert from "node:assert/strict";
import { mkdtempSync, readFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, test } from "node:test";
import { inflateSync, crc32 } from "node:zlib";

import { SMALL, THREADS, X, Y } from "./helper.js";

const { numTrees, ...OPTIONS } = SMALL;

export function plotSuite(name, bart, { files }) {
  describe(`${name}: plots`, () => {
    let model, classifier, importance, pairs, rmses, chosen, figures;
    const middle = Y.reduce((a, b) => a + b) / Y.length;

    test("the results behind the plots", async () => {
      model = await bart.fit(X, Y, SMALL);
      classifier = await bart.fit(X, Y.map((v) => v > middle), SMALL);
      importance = await bart.varImportance(X, Y, { ...OPTIONS, numReplicates: 3, numTrees: 5 });
      assert.deepEqual([importance.features, importance.proportions.rows, importance.proportions.columns], [["x1", "x2", "x3"], 3, 3]);
      for (let i = 0; i < 3; i++) assert.ok(Math.abs(importance.proportions.row(i).reduce((a, b) => a + b) - 1) < 1e-12);
      assert.ok(importance.mean.x1 > importance.mean.x2 && Object.values(importance.sd).every((s) => s >= 0));
      const byTrees = await bart.varImportance(X, Y, { ...OPTIONS, numReplicates: 3, numTrees: 5, countTrees: true });
      assert.notDeepEqual(byTrees.proportions.data, importance.proportions.data);
      pairs = await bart.interactions(X, Y, { ...OPTIONS, numReplicates: 3, numTrees: 5 });
      assert.ok(pairs.mean.rows === 3 && Number.isNaN(pairs.mean.get(2, 0)) && pairs.mean.get(0, 0) >= 0 && pairs.sd.columns === 3);
      rmses = await bart.rmseByNumTrees(X, Y, [2, 10], { ...OPTIONS, numReplicates: 2 });
      const sum = (values) => values.reduce((a, b) => a + b);
      assert.ok(rmses.rmses.rows === 2 && rmses.rmses.columns === 2 && sum(rmses.rmses.column(1)) < sum(rmses.rmses.column(0)));
      assert.deepEqual((await bart.rmseByNumTrees(X, Y, [2, 10], { ...OPTIONS, numReplicates: 2 })).rmses.data, rmses.rmses.data);
      chosen = await bart.selectVariables(X, Y, { numReplicates: 2, numPermutations: 20, numTrees: 5, numThreads: THREADS, model: { numBurnIn: 20, numSamples: 40, numChains: 2, seed: 3 } });
      const share = chosen.inclusionProportions, names = Object.keys(share);
      assert.deepEqual(names.filter((f) => share[f] > chosen.localCutoffs[f]).sort(), [...chosen.local].sort());
      assert.deepEqual(names.filter((f) => share[f] > chosen.globalMaxCutoff).sort(), [...chosen.globalMax].sort());
      assert.deepEqual(names.filter((f) => share[f] > chosen.globalSeCutoffs[f]).sort(), [...chosen.globalSe].sort());
      const depths = model.treeDepths(), nodes = model.treeNumNodes();
      assert.deepEqual([depths.rows, depths.columns, nodes.rows, nodes.columns], [40, 10, 40, 10]);
      assert.ok(nodes.data.every((n, i) => n >= 2 * depths.data[i] + 1));
      const record = model.samplerRecord();
      assert.deepEqual([record.numIterations, record.numChains, record.numBurnIn, record.thin, record.sigsqs.rows, record.sigsqs.columns], [40, 2, 20, 1, 41, 2]);
      // the draw that is kept with the trees of an iteration is the one they were drawn with: that of the iteration before
      assert.deepEqual(Array.from(record.sigsqs.column(0).subarray(20, 40)), Array.from(model.sigsqs().subarray(0, 20)));
      assert.ok(record.acceptance.get(0, 0) === 0 && record.acceptance.data.every((a) => a >= 0 && a <= 1));
      await assert.rejects(bart.varImportance(X, Y, { numReplicates: 1 }), /at least 2/);
    });

    test("every figure has a description and pixels", async () => {
      const { plots } = bart;
      figures = {
        "error assumptions": [await plots.errorAssumptions(model, X, Y), 2],
        "error assumptions against y": [await plots.errorAssumptions(model, X, Y, { against: "response" }), 2],
        convergence: [plots.convergenceDiagnostics(model), 4],
        "convergence of a classification": [plots.convergenceDiagnostics(classifier), 3],
        "one convergence plot": [plots.convergenceDiagnostics(model, ["treeDepths"]), 1],
        "y against its fit": [await plots.yVsYhat(model, X, Y), 1],
        "credible intervals": [await plots.yVsYhat(model, X, Y, { intervals: "credible" }), 1],
        "prediction intervals": [await plots.yVsYhat(model, X, Y, { intervals: "prediction", coverage: 0.9, inSample: false }), 1],
        "sigma^2": [plots.sigsqsHistogram(model), 1],
        sigma: [plots.sigsqsHistogram(model, { sigma: true, coverage: 0.5 }), 1],
        "partial dependence": [await plots.partialDependence(model, X, "x1", [0.1, 0.3, 0.5, 0.7, 0.9]), 1],
        "partial dependence of a classification": [await plots.partialDependence(classifier, X, 0, [0.2, 0.5, 0.8]), 1],
        importance: [importance.figure(), 1],
        interactions: [pairs.figure({ numPlot: 3 }), 1],
        "rmse by number of trees": [rmses.figure(), 1],
        "permutation test": [(await bart.permutationTest(X, Y, { ...SMALL, columns: "x1", numPermutations: 9 })).figure(), 1],
        "variable selection": [chosen.figure(), 2],
      };
      for (const [what, [figure, panels]] of Object.entries(figures)) {
        const description = figure.description;
        assert.equal(description.reduce((n, part) => n + part.panels.length, 0), panels, what);
        assert.deepEqual(JSON.parse(JSON.stringify(figure)), description);
        for (const part of description) for (const panel of part.panels) assert.ok(panel.layers.length > 0, what);
        const image = figure.pixels({ width: 300, height: 200 });
        assert.ok(image.data instanceof Uint8ClampedArray && image.width === 300 && image.height === 200 && image.data.length === 300 * 200 * 4, what);
        assert.ok(new Set(new Uint32Array(image.data.buffer, image.data.byteOffset, 300 * 200)).size > 2, what);
        assert.deepEqual(Array.from(figure.png({ width: 300, height: 200 }).subarray(0, 8)), [137, 80, 78, 71, 13, 10, 26, 10], what);
      }
      const one = figures["sigma^2"][0];
      assert.notDeepEqual(one.pixels({ width: 300, height: 200, scale: 2 }).data, one.pixels({ width: 300, height: 200 }).data);
      assert.deepEqual([one.pixels().width, one.pixels().height], [800, 600]);
      assert.throws(() => one.pixels({ width: 10, height: 10 }), (e) => e instanceof bart.BartError && /pixels/.test(e.message));
    });

    test("a PNG file holds exactly the pixels", async () => {
      for (const [what, width, height] of [["sigma^2", 121, 81], ["convergence", 240, 160]]) {
        const figure = figures[what][0];
        let file = figure.png({ width, height });
        if (files) {
          const path = join(mkdtempSync(join(tmpdir(), "bartmachine-")), "figure.png");
          await figure.save(path, { width, height });
          file = readFileSync(path);
        } else {
          await assert.rejects(figure.save("figure.png"), /no files/);
        }
        const view = new DataView(file.buffer, file.byteOffset, file.length);
        assert.deepEqual([view.getUint32(16), view.getUint32(20), file[24], file[25]], [width, height, 8, 6]);
        const parts = [];
        for (let at = 8; at < file.length; ) {
          const size = view.getUint32(at);
          assert.equal(crc32(file.subarray(at + 4, at + 8 + size)), view.getUint32(at + 8 + size));
          if (String.fromCharCode(...file.subarray(at + 4, at + 8)) === "IDAT") parts.push(file.subarray(at + 8, at + 8 + size));
          at += 12 + size;
        }
        const rows = inflateSync(Buffer.concat(parts));
        const pixels = figure.pixels({ width, height }).data;
        for (let line = 0; line < height; line++) {
          const row = rows.subarray(line * (1 + width * 4), (line + 1) * (1 + width * 4));
          assert.equal(row[0], 0);
          assert.ok(Buffer.from(pixels.buffer, pixels.byteOffset + line * width * 4, width * 4).equals(row.subarray(1)), `${what}, line ${line}`);
        }
      }
    });

    test("what cannot be plotted", async () => {
      const { plots } = bart;
      const loaded = bart.fromBytes(model.toBytes());
      assert.deepEqual([loaded.samplerRecord().numIterations, loaded.samplerRecord().sigsqs, loaded.samplerRecord().acceptance], [0, null, null]);
      assert.throws(() => plots.convergenceDiagnostics(loaded), bart.BartError);
      assert.ok(plots.sigsqsHistogram(loaded).png({ width: 100, height: 100 }).length > 0); // the draws are in the file
      await assert.rejects(plots.errorAssumptions(classifier, X, Y), /regression/);
      await assert.rejects(plots.yVsYhat(classifier, X, Y), /regression/);
      assert.throws(() => plots.sigsqsHistogram(classifier), /regression/);
      assert.throws(() => plots.convergenceDiagnostics(model, ["trees"]), /no plot/);
      assert.throws(() => plots.convergenceDiagnostics(classifier, ["sigsqs"]), /no sigma/);
      await assert.rejects(plots.yVsYhat(model, X, Y, { intervals: "both" }), /intervals must be/);
      loaded.free();
      assert.throws(() => plots.sigsqsHistogram(loaded), /the model was freed/);
    });
  });
}
