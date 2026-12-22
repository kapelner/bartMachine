#!/usr/bin/env node
if (process.argv.length > 2) {
  if (["--version", "-V"].includes(process.argv[2])) {
    const { VERSION } = await import("../lib/version.js");
    console.log(`bartmachine-mcp ${VERSION}`);
    process.exit(0);
  }
  console.error("bartmachine-mcp takes no arguments: an MCP client starts it and talks to it over stdin and stdout.");
  process.exit(1);
}
const { main } = await import("../lib/server.js");
await main();
