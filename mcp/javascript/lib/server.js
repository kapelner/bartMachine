// The Model Context Protocol over stdio: one JSON-RPC message per line. Nothing but protocol messages is written to stdout.
import { writeSync } from "node:fs";
import { createInterface } from "node:readline";

import { forJson, ToolError } from "./data.js";
import { DEFINITIONS, Drawn, engineVersion, Session } from "./tools.js";
import { VERSION } from "./version.js";

const PROTOCOLS = ["2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05"];
const INSTRUCTIONS =
  "Fit BART models (bartMachine) and predict with uncertainty. Start with fit_model (or fit_causal, fit_survival, fit_recurrent, fit_hurdle, fit_count), then use its " +
  "model_id with predict, summarize_model, variable_importance, partial_dependence or convergence_diagnostics, and check it with the check_ tools, first " +
  "check_calibration. A call answers when its work is done. Time grows with rows x num_trees x (num_burn_in + num_samples) x num_chains, " +
  "and tune, cross_validate, the permutation tests and most check_ tools refit the model many times: " +
  "if a client gives up on long calls, begin with fewer rows, trees or folds. " +
  "save_model writes a file every language of bartMachine reads. Not in this server, but in R's (bartMachine::mcp_serve()): RDS files. This server works on one thread. bartMachine ";

const success = (id, result) => ({ jsonrpc: "2.0", id, result });
const failure = (id, code, message) => ({ jsonrpc: "2.0", id, error: { code, message } });

export class Server {
  session = new Session();

  /** The answer to a message, or null for one that has none */
  async handle(message) {
    if (Array.isArray(message)) { // a batch (protocol 2025-03-26)
      if (message.length === 0) return failure(null, -32600, "an empty batch");
      const answers = [];
      for (const m of message) {
        const answer = await this.handle(m);
        if (answer !== null) answers.push(answer);
      }
      return answers.length ? answers : null;
    }
    if (message === null || typeof message !== "object") return failure(null, -32600, "a message must be an object");
    if (!("method" in message) || !("id" in message)) return null; // a response to us, or a notification
    const { id, method } = message;
    const params = message.params ?? {};
    if (typeof params !== "object" || Array.isArray(params)) return failure(id, -32602, "params must be an object");
    switch (method) {
      case "initialize":
        return success(id, {
          protocolVersion: PROTOCOLS.includes(params.protocolVersion) ? params.protocolVersion : PROTOCOLS[0],
          capabilities: { tools: {} },
          serverInfo: { name: "bartmachine", version: VERSION },
          instructions: INSTRUCTIONS + engineVersion(),
        });
      case "ping":
        return success(id, {});
      case "tools/list":
        return success(id, { tools: DEFINITIONS });
      case "tools/call":
        return this.#call(id, params);
      default:
        return failure(id, -32601, `method not found: ${method}`);
    }
  }

  async #call(id, { name, arguments: given }) {
    if (!DEFINITIONS.some((d) => d.name === name)) return failure(id, -32602, `unknown tool: ${name}`);
    try {
      const result = await this.session.call(name, given ?? {}), drawn = result instanceof Drawn;
      const content = [{ type: "text", text: JSON.stringify(forJson(drawn ? result.answer : result)) }];
      if (drawn) content.push({ type: "image", data: result.png.toString("base64"), mimeType: "image/png" });
      return success(id, { content, isError: false });
    } catch (e) {
      // the messages of the engine (BartError) and of the system (e.g. ENOENT) say what is wrong; anything else is a defect of the server
      const known = e instanceof ToolError || typeof e?.code === "string";
      if (!known) console.error(e);
      const message = known ? e.message : `internal error of the server (${e})`;
      return success(id, { content: [{ type: "text", text: `Error: ${message}` }], isError: true });
    }
  }
}

function write(answer) {
  let bytes = Buffer.from(JSON.stringify(answer) + "\n");
  while (bytes.length > 0) {
    try {
      bytes = bytes.subarray(writeSync(1, bytes));
    } catch (e) {
      if (e.code === "EAGAIN") Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 5); // a full pipe that does not block
      else if (e.code === "EPIPE") process.exit(0); // the client has gone
      else throw e;
    }
  }
}

export async function main() {
  // stdout is the protocol's: whatever else is printed goes to stderr
  console.log = console.info = console.debug = console.error;
  const server = new Server();
  for await (const line of createInterface({ input: process.stdin, crlfDelay: Infinity })) {
    if (line.trim() === "") continue;
    let message;
    try {
      message = JSON.parse(line);
    } catch {
      write(failure(null, -32700, "parse error"));
      continue;
    }
    const answer = await server.handle(message);
    if (answer !== null) write(answer);
  }
}
