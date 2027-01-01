"""The Model Context Protocol over stdio: one JSON-RPC message per line. Nothing but protocol messages is written to stdout."""
from __future__ import annotations

import base64
import json
import os
import sys
import traceback
from typing import Any

import bartmachine

from . import __version__
from .data import ToolError, for_json
from .tools import DEFINITIONS, Drawn, Session

PROTOCOLS = ("2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05")
INSTRUCTIONS = (
    "Fit BART models (bartMachine) and predict with uncertainty. Start with fit_model (or fit_causal, fit_survival, fit_recurrent, fit_hurdle, fit_count), then use its "
    "model_id with predict, summarize_model, variable_importance, partial_dependence or convergence_diagnostics, and check it with the check_ tools, first check_calibration. "
    "A call answers when its work is done. Time grows with rows x num_trees x (num_burn_in + num_samples) x num_chains, "
    "and tune, cross_validate, the permutation tests and most check_ tools refit the model many times: if a client gives up on long calls, begin with fewer rows, trees or folds. save_model writes a file every language of "
    "bartMachine reads. Not in this server, but in R's (bartMachine::mcp_serve()): RDS files. bartMachine "
)


class Server:
    def __init__(self, num_threads: int = 2) -> None:
        self.session = Session(num_threads)

    def handle(self, message: Any) -> Any:
        """The answer to a message, or None for one that has none"""
        if isinstance(message, list):  # a batch (protocol 2025-03-26)
            if not message:
                return _failure(None, -32600, "an empty batch")
            return [answer for answer in map(self.handle, message) if answer is not None] or None
        if not isinstance(message, dict):
            return _failure(None, -32600, "a message must be an object")
        if "method" not in message or "id" not in message:  # a response to us, or a notification
            return None
        number, method = message["id"], message["method"]
        params = message.get("params") or {}
        if not isinstance(params, dict):
            return _failure(number, -32602, "params must be an object")
        if method == "initialize":
            wanted = params.get("protocolVersion")
            return _success(number, {
                "protocolVersion": wanted if wanted in PROTOCOLS else PROTOCOLS[0],
                "capabilities": {"tools": {}},
                "serverInfo": {"name": "bartmachine", "version": __version__},
                "instructions": INSTRUCTIONS + bartmachine.engine_version(),
            })
        if method == "ping":
            return _success(number, {})
        if method == "tools/list":
            return _success(number, {"tools": DEFINITIONS})
        if method == "tools/call":
            return self._call(number, params)
        return _failure(number, -32601, f"method not found: {method}")

    def _call(self, number: Any, params: dict[str, Any]) -> dict[str, Any]:
        name = params.get("name")
        if name not in self.session.tools:
            return _failure(number, -32602, f"unknown tool: {name}")
        images: list[dict[str, str]] = []
        try:
            answer, is_error = self.session.call(name, params.get("arguments") or {}), False
            if isinstance(answer, Drawn):
                images = [{"type": "image", "data": base64.b64encode(answer.png).decode("ascii"), "mimeType": "image/png"}]
                answer = answer.answer
            answer = json.dumps(for_json(answer), ensure_ascii=False)
        except (ToolError, ValueError, TypeError, OSError, RuntimeError, MemoryError) as e:  # the engine's messages say what is wrong
            answer, images, is_error = f"Error: {e or type(e).__name__}", [], True
        except Exception as e:  # a defect of the server
            traceback.print_exc(file=sys.stderr)
            answer, images, is_error = f"Error: internal error of the server ({type(e).__name__}: {e})", [], True
        return _success(number, {"content": [{"type": "text", "text": answer}, *images], "isError": is_error})


def _success(number: Any, result: Any) -> dict[str, Any]:
    return {"jsonrpc": "2.0", "id": number, "result": result}


def _failure(number: Any, code: int, message: str) -> dict[str, Any]:
    return {"jsonrpc": "2.0", "id": number, "error": {"code": code, "message": message}}


def threads_from_environment() -> int:
    try:
        return max(1, int(os.environ.get("BARTMACHINE_MCP_THREADS", "2")))
    except ValueError:  # e.g. an unset option of a client's configuration
        return 2


def main() -> None:
    os.environ.setdefault("MPLBACKEND", "Agg")  # no windows, should the package draw with matplotlib
    if len(sys.argv) > 1:
        if sys.argv[1] in ("--version", "-V"):
            print(f"bartmachine-mcp {__version__} (engine {bartmachine.engine_version()})")
            return
        sys.exit("bartmachine-mcp takes no arguments: an MCP client starts it and talks to it over stdin and stdout.\n"
                 "BARTMACHINE_MCP_THREADS sets the threads of the engine (default 2).")
    # the protocol keeps the real stdout; whatever else is printed, also by compiled code, goes to stderr
    out = os.fdopen(os.dup(1), "wb")
    os.dup2(2, 1)
    server = Server(threads_from_environment())
    try:
        for line in sys.stdin.buffer:
            if not line.strip():
                continue
            try:
                message = json.loads(line)
            except ValueError:  # also of bytes that are not UTF-8
                answer: Any = _failure(None, -32700, "parse error")
            else:
                answer = server.handle(message)
            if answer is not None:
                out.write(json.dumps(answer, ensure_ascii=False).encode("utf-8", "replace") + b"\n")
                out.flush()
    except (KeyboardInterrupt, BrokenPipeError):  # the client has gone
        pass
