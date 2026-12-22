// Copies the WebAssembly build of the npm package bartmachine (../../javascript: npm run build:wasm) into vendor/, which the npm package and the Claude Desktop
// extension of this server carry. A dependency on bartmachine would run its install script, which compiles the addon on platforms without a prebuild (Alpine).
import { cpSync, existsSync, mkdirSync, readFileSync, rmSync, statSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const here = join(dirname(fileURLToPath(import.meta.url)), "..");
const from = process.argv[2] ?? join(here, "..", "..", "javascript"), to = join(here, "vendor");
const files = ["lib/api.js", "lib/wasm.js", "wasm/bartmachine.mjs", "wasm/bartmachine.wasm", "engine/LICENSES", "LICENSE"];
const missing = files.filter((f) => !existsSync(join(from, f)));
if (missing.length) {
  console.error(`missing in ${from}: ${missing.join(", ")} (npm run vendor and npm run build:wasm there make them)`);
  process.exit(1);
}
const source = join(from, "src", "wasm.cpp");
if (existsSync(source) && statSync(source).mtimeMs > statSync(join(from, "wasm/bartmachine.wasm")).mtimeMs) {
  console.error(`warning: ${from}/wasm is older than src/wasm.cpp: build it again (npm run vendor and npm run build:wasm there)`);
}
rmSync(to, { recursive: true, force: true });
for (const f of files) {
  mkdirSync(dirname(join(to, f)), { recursive: true });
  cpSync(join(from, f), join(to, f), { recursive: true });
}
const { version } = JSON.parse(readFileSync(join(from, "package.json"), "utf8"));
writeFileSync(join(to, "package.json"), JSON.stringify({ name: "bartmachine-wasm-copy", version, private: true, type: "module" }, null, 2) + "\n");
console.log(`bartmachine ${version} (WebAssembly) in ${to}`);
