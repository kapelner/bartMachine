// The figures: plotSuite(name, api), for the addon and for WebAssembly
import assert from "node:assert/strict";
import { mkdtempSync, readdirSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, test } from "node:test";
import { inflateSync, crc32 } from "node:zlib";

import { FOLDER, reference, SMALL, THREADS, X, Y } from "./helper.js";

const { numTrees, ...OPTIONS } = SMALL;

export function plotSuite(name, bart, { files }) {
  describe(`${name}: plots`, () => {
    let model, classifier, importance, pairs, rmses, chosen, figures;
    const middle = Y.reduce((a, b) => a + b) / Y.length;

    test("the results behind the plots", async () => {
      model = await bart.bartMachine(X, Y, SMALL);
      classifier = await bart.bartMachine(X, Y.map((v) => v > middle), SMALL);
      importance = await bart.investigateVarImportance(X, Y, { ...OPTIONS, numReplicates: 3, numTrees: 5 });
      assert.deepEqual([importance.features, importance.proportions.rows, importance.proportions.columns], [["x1", "x2", "x3"], 3, 3]);
      for (let i = 0; i < 3; i++) assert.ok(Math.abs(importance.proportions.row(i).reduce((a, b) => a + b) - 1) < 1e-12);
      assert.ok(importance.mean.x1 > importance.mean.x2 && Object.values(importance.sd).every((s) => s >= 0));
      const byTrees = await bart.investigateVarImportance(X, Y, { ...OPTIONS, numReplicates: 3, numTrees: 5, type: "trees" });
      assert.notDeepEqual(byTrees.proportions.data, importance.proportions.data);
      pairs = await bart.interactionInvestigator(X, Y, { ...OPTIONS, numReplicates: 3, numTrees: 5 });
      assert.ok(pairs.mean.rows === 3 && Number.isNaN(pairs.mean.get(2, 0)) && pairs.mean.get(0, 0) >= 0 && pairs.sd.columns === 3);
      rmses = await bart.rmseByNumTrees(X, Y, [2, 10], { ...OPTIONS, numReplicates: 2 });
      const sum = (values) => values.reduce((a, b) => a + b);
      assert.ok(rmses.rmses.rows === 2 && rmses.rmses.columns === 2 && sum(rmses.rmses.column(1)) < sum(rmses.rmses.column(0)));
      assert.deepEqual((await bart.rmseByNumTrees(X, Y, [2, 10], { ...OPTIONS, numReplicates: 2 })).rmses.data, rmses.rmses.data);
      chosen = await bart.varSelectionByPermute(X, Y, { numReplicates: 2, numPermutations: 20, numTrees: 5, numThreads: THREADS, model: { numBurnIn: 20, numSamples: 40, numChains: 2, seed: 3 } });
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
      assert.deepEqual(Array.from(record.sigsqs.column(0).subarray(20, 40)), Array.from(model.getSigsqs().subarray(0, 20)));
      assert.ok(record.acceptance.get(0, 0) === 0 && record.acceptance.data.every((a) => a >= 0 && a <= 1));
      await assert.rejects(bart.investigateVarImportance(X, Y, { numReplicates: 1 }), /at least 2/);
    });

    test("the engine's sums and means, which are R's bit for bit", () => {
      assert.equal(bart.reduce, undefined);  // internal, not exported
      const { reduce } = bart.default[Symbol.for("bartmachine.internal")];
      const x = new bart.Matrix(Float64Array.from([1, NaN, 2, NaN, NaN, NaN]), 3, 2);  // 3 x 2, column-major: the second column all NaN
      const means = reduce(x, { mean: true, skipNan: true });
      assert.ok(means instanceof Float64Array && means.length === 2 && means[0] === 1.5 && Number.isNaN(means[1]));
      assert.ok(Number.isNaN(reduce(x, { mean: true })[0]));
      assert.deepEqual(Array.from(reduce(x, { ofRows: true, skipNan: true })), [1, 0, 2]);
      const sums = reduce(new bart.Matrix(Float64Array.from([0.1, 1, 0.2, 2, 0.3, 3]), 2, 3), { ofRows: true });
      assert.deepEqual(Array.from(sums), [0.1 + 0.2 + 0.3, 6]);
      assert.deepEqual(Array.from(reduce([1e16, 1, -1e16, 1])), [1]);  // plain doubles in index order, not compensated
      assert.deepEqual(Array.from(reduce([1, null, 3], { mean: true, skipNan: true })), [2]);
      const columnMeans = reduce(importance.proportions, { mean: true });
      importance.features.forEach((f, j) => assert.equal(importance.mean[f], columnMeans[j]));
    });

    test("the errors of predictions are the engine's (R's bart_errors_cpp)", async () => {
      const y = [1, 2, 3, 5], prediction = [1, 2.5, 4, 4];
      const errors = bart.regressionErrors(y, prediction);
      assert.deepEqual(Object.keys(errors), ["L1_err", "L2_err", "rmse", "PseudoRsq"]);
      assert.ok(errors.L1_err === 2.5 && errors.L2_err === 2.25 && Math.abs(errors.PseudoRsq - (1 - 2.25 / 8.75)) < 1e-15);
      const prob = [0.9, 0.2, 0.4, 0.6, 0.7];
      const classes = bart.classificationErrors([true, false, true, false, true], prob);
      assert.deepEqual(classes.counts, [[2, 1], [1, 1]]); // actual by predicted, the class of the probabilities first
      assert.equal(classes.misclassification_error, 0.4);
      assert.ok(Math.abs(classes.brier_score - (0.01 + 0.04 + 0.36 + 0.36 + 0.09) / 5) < 1e-15);
      assert.deepEqual(bart.classificationErrors([1, 0, 1, 0, 1], prob, { probRuleClass: 0.65 }).counts, [[2, 1], [0, 2]]);
      assert.throws(() => bart.regressionErrors(y, prediction.slice(0, 3)), /one prediction/);
      assert.throws(() => bart.classificationErrors([2, 0], [0.1, 0.2]), /for the class/);
      // out-of-fold predictions, as R's k_fold_cv reports them: the same numbers for the same data, by == (no tolerance)
      const cv = await bart.kFoldCv(X, Y, {}, { ...SMALL, kFolds: 3 });
      const oof = cv.predictions.column(0);
      assert.deepEqual(bart.regressionErrors(Y, oof), bart.regressionErrors(Float64Array.from(Y), Float64Array.from(oof)));
      const e = bart.regressionErrors(Y, oof);
      assert.ok(Math.abs(e.rmse - Math.sqrt(Array.from(oof, (p, i) => (p - Y[i]) ** 2).reduce((a, b) => a + b) / Y.length)) < 1e-12);
    });

    test("predictBartMachineArr is the engine's average of the models' predictions (R's predict() of a bartMachineArr)", async () => {
      const second = await bart.bartMachine(X, Y, { ...SMALL, seed: 99 });
      const one = await model.predict(X);
      assert.deepEqual(await bart.predictBartMachineArr([model, model], X), one);
      assert.deepEqual(await bart.predictBartMachineArr([model], X), one);
      const both = await bart.predictBartMachineArr([model, second], X, { numThreads: 1 });
      assert.notDeepEqual(both, one);
      const two = await second.predict(X);
      both.forEach((m, i) => assert.ok(Math.abs(m - (one[i] + two[i]) / 2) < 1e-12));
      assert.deepEqual(await bart.predictBartMachineArr([second, model], X), await bart.predictBartMachineArr([second, model], X, { numThreads: 2 }));
      const other = await bart.bartMachine(X.map((r) => r.slice(0, 2)), Y, SMALL); // other columns
      await assert.rejects(bart.predictBartMachineArr([model, other], X));
      await assert.rejects(bart.predictBartMachineArr([model, classifier], X));
      await assert.rejects(bart.predictBartMachineArr([], X), /one or more models/);
    });

    test("every figure has a description and pixels", async () => {
      const { plots } = bart;
      figures = {
        "normality of the errors": [model.checkAssumptionErrorNormality().figure, 1],
        "variance of the errors": [(await model.checkAssumptionHomoskedasticity(X, { tests: "white" })).figure, 1],
        "variance of the errors against y": [(await model.checkAssumptionHomoskedasticity(X, { tests: "white", heteroPlot: "ys" })).figure, 1],
        convergence: [plots.plotConvergenceDiagnostics(model), 4],
        "convergence of a classification": [plots.plotConvergenceDiagnostics(classifier), 3],
        "one convergence plot": [plots.plotConvergenceDiagnostics(model, ["tree_depths"]), 1],
        "y against its fit": [await plots.plotYVsYhat(model, X, Y), 1],
        "credible intervals": [await plots.plotYVsYhat(model, X, Y, { intervals: "credible" }), 1],
        "prediction intervals": [await plots.plotYVsYhat(model, X, Y, { intervals: "prediction", confLevel: 0.9, inSample: false }), 1],
        "sigma^2": [plots.sigsqsHistogram(model), 1],
        sigma: [plots.sigsqsHistogram(model, { sigma: true, confLevel: 0.5 }), 1],
        "partial dependence": [(await model.pdPlot(X, "x1", [0.1, 0.3, 0.5, 0.7, 0.9])).figure, 1],
        "partial dependence of a classification": [(await classifier.pdPlot(X, 0, [0.2, 0.5, 0.8])).figure, 1],
        importance: [importance.figure(), 1],
        interactions: [pairs.figure({ numVarPlot: 3 }), 1],
        "rmse by number of trees": [rmses.figure(), 1],
        "permutation test": [(await bart.covImportanceTest(X, Y, { ...SMALL, covariates: "x1", numPermutations: 9 })).figure(), 1],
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

    test("the trees drawn to files", async () => {
      const few = { numBurnIn: 5, numSamples: 2, numChains: 1, seed: 1 };
      const thirds = Y.map((v) => (v < middle - 1 ? "a" : v < middle + 1 ? "b" : "c"));
      if (!files) {
        await assert.rejects(bart.bartMachine(X, Y, { ...few, printTreeIllustrations: true }), /a browser has none/);
        await assert.rejects(bart.bartMachineCV(X, Y, { ...few, printTreeIllustrations: true }), /a browser has none/);
        return;
      }
      const { x, y } = reference("regression");
      const fit = { numTrees: 3, numBurnIn: 50, numSamples: 4, numChains: 1, seed: 5 };
      const sizes = readFileSync(join(FOLDER, "illustrations", "layouts.txt"), "utf8").split("\n").map((line) => line.split("\t"))
        .filter(([what, model]) => what === "size" && model === "small").map((fields) => fields.slice(3).map(Number));
      const before = process.cwd(), folder = mkdtempSync(join(tmpdir(), "bart-")), log = console.log, said = [];
      process.chdir(folder);
      try {
        const plain = await bart.bartMachine(x, y, fit);
        assert.deepEqual(readdirSync("."), []);
        console.log = (text) => said.push(text);
        const drawn = await bart.bartMachine(x, y, { ...fit, verbose: true, printTreeIllustrations: true });
        console.log = log;
        assert.equal(said.at(-1), "printing the illustrations of the trees of 4 posterior samples, which is slow...");
        assert.deepEqual(drawn.toBytes(), plain.toBytes());
        assert.deepEqual(readdirSync(".").sort(), [1, 2, 3, 4].map((g) => `BART_sample_0000${g}.png`));
        assert.equal(sizes.length, 4);
        sizes.forEach(([width, height], g) => {
          const file = readFileSync(`BART_sample_0000${g + 1}.png`);
          assert.deepEqual([file.toString("latin1", 1, 4), file.readUInt32BE(16), file.readUInt32BE(20)], ["PNG", width, height]);
          assert.equal(inflateSync(file.subarray(821, 821 + file.readUInt32BE(813))).length, height * (width + 1));
        });
        readdirSync(".").forEach((name) => rmSync(name));
        for (const other of [() => bart.bartMachineExtended(X, Y, { ...few, numTrees: 2, heteroskedastic: true, printTreeIllustrations: true }),
          () => bart.bartMachineOrdinal(X, thirds, ["a", "b", "c"], { ...few, numTrees: 2, printTreeIllustrations: true }),
          () => bart.bartMachineCV(X, Y, { ...few, numTreesCvs: [2], kCvs: [2], kFolds: 2, printTreeIllustrations: true }),
          () => bart.bartMachineCV(X, thirds, { ...few, levels: ["a", "b", "c"], numTreesCvs: [2], kCvs: [2], kFolds: 2, printTreeIllustrations: true })]) {
          await other();
          assert.deepEqual(readdirSync(".").sort(), ["BART_sample_00001.png", "BART_sample_00002.png"]);
          readdirSync(".").forEach((name) => rmSync(name));
        }
        // with responseTransform: "log", by bartMachine() and by the cross-validation: once
        const lowest = Math.min(...y), positive = Array.from(y, (v) => v - lowest + 1);
        const ofLog = await bart.bartMachine(x, positive, { ...fit, responseTransform: "log", printTreeIllustrations: true });
        assert.ok(ofLog instanceof bart.ExtendedModel);
        assert.deepEqual(readdirSync(".").sort().map((name) => readFileSync(name)).map((file) => [file.readUInt32BE(16), file.readUInt32BE(20)]),
          readFileSync(join(FOLDER, "illustrations", "layouts.txt"), "utf8").split("\n").map((line) => line.split("\t"))
            .filter(([what, model]) => what === "size" && model === "small_log").map((fields) => fields.slice(3).map(Number)));
        assert.equal(readdirSync(".").length, 4);
        readdirSync(".").forEach((name) => rmSync(name));
        said.length = 0;
        console.log = (text) => said.push(text);
        const tuned = await bart.bartMachineCV(x, positive, { ...few, numTreesCvs: [2], kCvs: [2], kFolds: 2, responseTransform: "log", verbose: true, printTreeIllustrations: true });
        console.log = log;
        assert.ok(tuned.model instanceof bart.ExtendedModel);
        assert.equal(said.join("\n").split("printing the illustrations of the trees of 2 posterior samples").length, 2);
        assert.deepEqual(readdirSync(".").sort(), ["BART_sample_00001.png", "BART_sample_00002.png"]);
        readdirSync(".").forEach((name) => rmSync(name));
        await assert.rejects(bart.bartMachine(X, thirds, { ...few, printTreeIllustrations: true }), /three or more classes/);
        await assert.rejects(bart.bartMachineCV(X, thirds, { ...few, printTreeIllustrations: true }), /three or more classes/);
        await assert.rejects(bart.bartMachineHurdle(X, Y.map(Math.abs), { ...few, printTreeIllustrations: true }), /printTreeIllustrations/);
        assert.deepEqual(readdirSync("."), []);
      } finally {
        console.log = log;
        process.chdir(before);
      }
    });

    test("what cannot be plotted", async () => {
      const { plots } = bart;
      const loaded = bart.fromBytes(model.toBytes());
      assert.deepEqual([loaded.samplerRecord().numIterations, loaded.samplerRecord().sigsqs, loaded.samplerRecord().acceptance], [0, null, null]);
      assert.throws(() => plots.plotConvergenceDiagnostics(loaded), bart.BartError);
      assert.ok(plots.sigsqsHistogram(loaded).png({ width: 100, height: 100 }).length > 0); // the draws are in the file
      assert.throws(() => classifier.checkAssumptionErrorNormality(), /regression/);
      await assert.rejects(plots.plotYVsYhat(classifier, X, Y), /regression/);
      assert.throws(() => plots.sigsqsHistogram(classifier), /regression/);
      assert.throws(() => plots.plotConvergenceDiagnostics(model, ["trees"]), /no plot/);
      assert.throws(() => plots.plotConvergenceDiagnostics(classifier, ["sigsqs"]), /no sigma/);
      await assert.rejects(plots.plotYVsYhat(model, X, Y, { intervals: "both" }), /intervals must be/);
      loaded.free();
      assert.throws(() => plots.sigsqsHistogram(loaded), /the model was freed/);
    });
  });
}
