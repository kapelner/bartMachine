// require() through NODE_PATH, as a user would after the global install
const { readFileSync } = require("node:fs");
const bm = require("bartmachine");
const ref = process.argv[2];
const csv = (f) => { const [h, ...r] = readFileSync(`${ref}/${f}`, "utf8").trim().split("\n").map((l) => l.split(",")); return Object.fromEntries(h.map((n, j) => [n, r.map((x) => x[j])])); };
(async () => {
  const d = csv("data.csv");
  const X = { x1: d.x1.map((v) => (v === "" ? null : Number(v))), x2: d.x2.map(Number), group: d.group };
  const want = csv("predictions.csv").mean.map(Number);
  const got = Array.from(await bm.fromBytes(new Uint8Array(readFileSync(`${ref}/model.bart`))).predict(X));
  const equal = got.length === want.length && got.every((v, i) => v === want[i]);
  console.log("equal:", equal, got.length, "rows");
  process.exit(equal ? 0 : 1);
})();
