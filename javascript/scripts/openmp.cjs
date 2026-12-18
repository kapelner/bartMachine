// For binding.gyp: prints the folder of Homebrew's OpenMP library on macOS if its static library is there, else "none". Without OpenMP everything runs on one
// thread, with the same results.
const { execFileSync } = require("child_process");
const { existsSync } = require("fs");
let found = "none";
if (process.platform === "darwin") {
  try {
    const prefix = process.env.LIBOMP_PREFIX || execFileSync("brew", ["--prefix", "libomp"], { encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }).trim();
    if (existsSync(`${prefix}/lib/libomp.a`)) found = prefix;
  } catch { /* no Homebrew */ }
}
console.log(found);
