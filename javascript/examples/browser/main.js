// The page: starts the worker, shows its progress and results. The engine itself is only in the worker.
const $ = (id) => document.getElementById(id);
let worker = null;

function start() {
  worker = new Worker(new URL("./worker.js", import.meta.url), { type: "module" });
  worker.onmessage = ({ data }) => {
    if (data.type === "ready") {
      $("status").textContent = `Engine ${data.engineVersion} is ready.`;
      $("fit").disabled = false;
      if (new URLSearchParams(location.search).has("auto") && !$("result").textContent) $("fit").click(); // for tests of the page: fit at once
    } else if (data.type === "progress") {
      $("progress").value = data.share;
    } else if (data.type === "done") {
      finished();
      $("status").textContent = `Fitted in ${(data.seconds).toFixed(1)} s.`;
      $("result").textContent = data.text;
      // the pixels of a figure go to a canvas as they are
      const canvas = $("plot");
      canvas.width = data.image.width;
      canvas.height = data.image.height;
      canvas.getContext("2d").putImageData(new ImageData(data.image.data, data.image.width, data.image.height), 0, 0);
      canvas.hidden = false;
      const link = $("download");
      link.href = URL.createObjectURL(new Blob([data.model], { type: "application/octet-stream" }));
      link.download = "model.bart";
      link.hidden = false;
    } else if (data.type === "error") {
      finished();
      $("status").textContent = `Error: ${data.message}`;
    }
  };
  worker.onerror = (event) => {
    finished();
    $("status").textContent = `The worker failed: ${event.message}`;
  };
}

function finished() {
  $("fit").disabled = false;
  $("stop").disabled = true;
}

$("fit").disabled = true;
$("fit").onclick = () => {
  $("fit").disabled = true;
  $("stop").disabled = false;
  $("progress").value = 0;
  $("status").textContent = "Fitting...";
  worker.postMessage({ rows: Number($("rows").value), numTrees: Number($("trees").value), numSamples: Number($("samples").value) });
};
$("stop").onclick = () => {
  // A fit blocks the thread it runs on, so the worker cannot be asked to stop: it is ended, and a new one loads the engine again
  worker.terminate();
  $("stop").disabled = true;
  $("status").textContent = "Stopped. Loading the engine again...";
  start();
};
start();
