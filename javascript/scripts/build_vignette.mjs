// Makes docs/vignette.md from docs/vignette.src.md, the counterpart of R's vignette: runs every JavaScript block in order, in one module, with docs/ as
// the working directory, and puts what it printed below it. Copies the overview of BART and the appendix, which do not depend on the language, from
// bindings/vignette/theory.md into docs/vignette_theory.md.
//   node scripts/build_vignette.mjs        (the addon must be built; BARTMACHINE_VIGNETTE_NUMBERS: where to write the numbers that are compared with R's)
import { mkdirSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { crc32, deflateSync, inflateSync } from "node:zlib";
import { dirname, join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const root = join(dirname(fileURLToPath(import.meta.url)), "..");
const docs = join(root, "docs");
const theory = readFileSync(join(root, "..", "bindings", "vignette", "theory.md"), "utf8");
writeFileSync(join(docs, "vignette_theory.md"),
  "<!-- Copied from bindings/vignette/theory.md by scripts/build_vignette.mjs: do not edit. -->\n\n" +
  "The parts of R's vignette that do not depend on the language: its section \"Overview of BART\" and its appendix " +
  "\"Sampling to Modify Tree Structure\". The JavaScript vignette is [vignette.md](vignette.md).\n\n" +
  theory.replace(/^<!--.*?-->\s*/s, ""));

const source = readFileSync(join(docs, "vignette.src.md"), "utf8");
const blocks = [...source.matchAll(/^```js\n(.*?)^```\n/gms)].map((m) => m[1]);
const imports = [], bodies = [];
for (const block of blocks) {
  const lines = block.split("\n");
  imports.push(...lines.filter((line) => line.startsWith("import ")));
  bodies.push(lines.filter((line) => !line.startsWith("import ")).join("\n"));
}
const program = `
import { format as __format } from "node:util";
${imports.join("\n").replaceAll('"bartmachine"', JSON.stringify(pathToFileURL(join(root, "lib", "node.js")).href))}
export const outputs = [];
const __log = console.log;
console.log = (...values) => outputs[outputs.length - 1].push(__format(...values));
try {
${bodies.map((body) => `outputs.push([]);\n${body}`).join("\n")}
} finally {
  console.log = __log;
}
`;
mkdirSync(join(root, "build"), { recursive: true });
const file = join(root, "build", "vignette_run.mjs");
writeFileSync(file, program);
process.chdir(docs);
const { outputs } = await import(pathToFileURL(file).href);

let i = 0;
const vignette = source
  .replace(/^```js\n(.*?)^```\n/gms, (block) => {
    const printed = outputs[i++].join("\n");
    return printed === "" ? block : `${block}\n\`\`\`\n${printed}\n\`\`\`\n`;
  })
  .replace("It is made from `docs/vignette.src.md` by", "It is made from `docs/vignette.src.md` (edit that file, not this one) by");
writeFileSync(join(docs, "vignette.md"), vignette);

// The engine writes PNG files quickly rather than small: compress the images again, which leaves their pixels as they are
function recompress(file) {
  const png = readFileSync(file);
  const chunks = [];
  for (let at = 8; at < png.length;) {
    const size = png.readUInt32BE(at);
    chunks.push({ kind: png.toString("latin1", at + 4, at + 8), data: png.subarray(at + 8, at + 8 + size) });
    at += 12 + size;
  }
  const chunk = (kind, data) => {
    const out = Buffer.alloc(12 + data.length);
    out.writeUInt32BE(data.length, 0);
    out.write(kind, 4, "latin1");
    data.copy(out, 8);
    out.writeUInt32BE(crc32(out.subarray(4, 8 + data.length)), 8 + data.length);
    return out;
  };
  const pixels = inflateSync(Buffer.concat(chunks.filter((c) => c.kind === "IDAT").map((c) => c.data)));
  const parts = [png.subarray(0, 8)];
  for (const c of chunks) {
    if (c.kind === "IDAT") continue;
    if (c.kind === "IEND") parts.push(chunk("IDAT", deflateSync(pixels, { level: 9 })));
    parts.push(chunk(c.kind, c.data));
  }
  writeFileSync(file, Buffer.concat(parts));
}
for (const name of readdirSync(join(docs, "images"))) if (name.endsWith(".png")) recompress(join(docs, "images", name));
console.log(`wrote docs/vignette.md with the output of ${blocks.length} blocks, and docs/vignette_theory.md`);
