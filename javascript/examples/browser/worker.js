// The worker: loads the WebAssembly build and fits when the page asks. In a project with a bundler, the import is "bartmachine".
import * as bart from "../../lib/browser.js";

postMessage({ type: "ready", engineVersion: bart.engineVersion() });

onmessage = async ({ data: { rows, numTrees, numSamples } }) => {
  try {
    // Friedman's data: five predictors matter and five do not
    let state = 1;
    const uniform = () => (state = (Math.imul(state, 1103515245) + 12345) >>> 0) / 2 ** 32;
    const normal = () => Math.sqrt(-2 * Math.log(1 - uniform())) * Math.cos(2 * Math.PI * uniform());
    const x = Array.from({ length: rows }, () => Array.from({ length: 10 }, uniform));
    const y = x.map((r) => 10 * Math.sin(Math.PI * r[0] * r[1]) + 20 * (r[2] - 0.5) ** 2 + 10 * r[3] + 5 * r[4] + normal());
    const split = Math.floor(0.7 * rows);

    const started = performance.now();
    let last = 0;
    const model = await bart.bartMachine(x.slice(0, split), y.slice(0, split), {
      numTrees, numSamples, numChains: 4, seed: 1,
      onProgress(share) {
        if (share - last >= 0.01) postMessage({ type: "progress", share: (last = share) });
      },
    });
    const seconds = (performance.now() - started) / 1000;

    const xTest = x.slice(split), yTest = y.slice(split);
    const yHat = await model.predict(xTest);
    const intervals = await model.calcPredictionIntervals(xTest, { confLevel: 0.9 });
    const rmse = Math.sqrt(yHat.reduce((sum, v, i) => sum + (v - yTest[i]) ** 2, 0) / yHat.length);
    const covered = yTest.filter((v, i) => intervals.get(i, 0) <= v && v <= intervals.get(i, 1)).length / yTest.length;
    const shares = Object.entries(model.getVarPropsOverChain()).sort((a, b) => b[1] - a[1]);
    const { rhat } = model.convergence();
    const text = [
      `${split} rows fitted, ${xTest.length} held out`,
      `RMSE on the held-out rows: ${rmse.toFixed(3)} (the noise has standard deviation 1)`,
      `90% prediction intervals that hold the held-out responses: ${(100 * covered).toFixed(0)}%`,
      `R-hat of sigma^2: ${rhat.toFixed(3)}`,
      `share of the splits: ${shares.map(([name, share]) => `${name} ${share.toFixed(2)}`).join(", ")}`,
    ].join("\n");
    const figure = await bart.plots.plotYVsYhat(model, xTest, yTest, { intervals: "prediction", confLevel: 0.9, inSample: false });
    const image = figure.pixels({ width: 900, height: 600 });
    const bytes = model.toBytes();
    model.free(); // models hold memory of the WebAssembly module
    postMessage({ type: "done", seconds, text, image, model: bytes }, [image.data.buffer, bytes.buffer]);
  } catch (e) {
    postMessage({ type: "error", message: String(e?.message ?? e) });
  }
};
