// Makes README.md from README.src.md: runs every JavaScript block in order, in one module, and puts what it printed below it.
//   node scripts/build_readme.mjs        (the addon must be built)
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const root = join(dirname(fileURLToPath(import.meta.url)), "..");
const source = readFileSync(join(root, "README.src.md"), "utf8");
const blocks = [...source.matchAll(/^```js\n(.*?)^```\n/gms)].map((m) => m[1]);

// One module of all blocks: imports first, and a mark before each block that says where its output goes
const imports = [], bodies = [];
for (const block of blocks) {
  const lines = block.split("\n");
  imports.push(...lines.filter((line) => line.startsWith("import ")));
  bodies.push(lines.filter((line) => !line.startsWith("import ")).join("\n"));
}
const program = `
import { format as __format } from "node:util";
import { writeFileSync as __write } from "node:fs";
import { deflateSync as __deflate, crc32 as __crc32 } from "node:zlib";
${imports.join("\n").replaceAll('"bartmachine"', JSON.stringify(pathToFileURL(join(root, "lib", "node.js")).href))}
export const outputs = [];
const __log = console.log;
console.log = (...values) => outputs[outputs.length - 1].push(__format(...values));
// A compressed PNG file of a figure, in images/
function savePng(figure, name, size) {
  const { data, width, height } = figure.pixels(size);
  const rows = Buffer.alloc(height * (1 + width * 4));
  for (let line = 0; line < height; line++) Buffer.from(data.buffer, data.byteOffset + line * width * 4, width * 4).copy(rows, line * (1 + width * 4) + 1);
  const chunk = (kind, bytes) => {
    const out = Buffer.alloc(12 + bytes.length);
    out.writeUInt32BE(bytes.length, 0);
    out.write(kind, 4, "latin1");
    bytes.copy(out, 8);
    out.writeUInt32BE(__crc32(out.subarray(4, 8 + bytes.length)), 8 + bytes.length);
    return out;
  };
  const header = Buffer.alloc(13);
  header.writeUInt32BE(width, 0);
  header.writeUInt32BE(height, 4);
  header.set([8, 6, 0, 0, 0], 8);
  __write(${JSON.stringify(join(root, "images"))} + "/" + name, Buffer.concat([Buffer.from([137, 80, 78, 71, 13, 10, 26, 10]), chunk("IHDR", header), chunk("IDAT", __deflate(rows, { level: 9 })), chunk("IEND", Buffer.alloc(0))]));
}
${bodies.map((body) => `outputs.push([]);\n${body}`).join("\n")}
console.log = __log;
`;
mkdirSync(join(root, "build"), { recursive: true });
mkdirSync(join(root, "images"), { recursive: true });
const file = join(root, "build", "readme_run.mjs");
writeFileSync(file, program);
const { outputs } = await import(pathToFileURL(file).href);

let i = 0;
const readme = source
  .replace(/^```js\n(.*?)^```\n/gms, (block) => {
    const printed = outputs[i++].join("\n");
    return printed === "" ? block : `${block}\n\`\`\`\n${printed}\n\`\`\`\n`;
  })
  .replace("It is made from `README.src.md` by", "It is made from `README.src.md` (edit that file, not this one) by");
// R's summary says how long the fit took: a page that differs only there is kept as it was
const timeMasked = (text) => text.replace(/built in [0-9.]+ (secs|mins)/g, "built in TIME");
const readmeFile = join(root, "README.md");
if (!existsSync(readmeFile) || timeMasked(readFileSync(readmeFile, "utf8")) !== timeMasked(readme)) writeFileSync(readmeFile, readme);
console.log(`wrote README.md with the output of ${blocks.length} blocks`);
