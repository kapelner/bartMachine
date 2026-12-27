// The package bartmachine on its WebAssembly build (vendor/, made by scripts/vendor.mjs): nothing is compiled on the user's machine, and it works on one thread
import { readFile, writeFile } from "node:fs/promises";

import { createWasmApi } from "../vendor/lib/wasm.js";
import createModule from "../vendor/wasm/bartmachine.mjs";

export default createWasmApi(await createModule(), { numThreads: () => 1, read: (path) => readFile(path), write: (path, bytes) => writeFile(path, bytes) });
