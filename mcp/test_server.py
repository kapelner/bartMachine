#!/usr/bin/env python3
"""Tests of the bartMachine MCP server over stdio: python3 mcp/test_server.py (needs bartMachine >= 2.1.0 on R's library path,
e.g. R_LIBS=<library>). Starts the server, calls every tool, and checks the answers; exits 1 on the first failure."""
import json, os, random, subprocess, sys, tempfile

here = os.path.dirname(os.path.abspath(__file__))
proc = subprocess.Popen(["Rscript", os.path.join(here, "bartmachine_mcp.R")], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                        stderr=subprocess.DEVNULL, text=True)
next_id = 0

def call(method, params=None, notify=False):
    global next_id
    msg = {"jsonrpc": "2.0", "method": method}
    if params is not None:
        msg["params"] = params
    if not notify:
        next_id += 1
        msg["id"] = next_id
    proc.stdin.write(json.dumps(msg) + "\n"); proc.stdin.flush()
    if notify:
        return None
    answer = json.loads(proc.stdout.readline())  # any stray output on stdout fails here
    assert answer["id"] == next_id, answer
    return answer

def tool(name, **arguments):
    result = call("tools/call", {"name": name, "arguments": arguments})["result"]
    text = result["content"][0]["text"]
    return result["isError"], (text if result["isError"] else json.loads(text))

def check(condition, what):
    if not condition:
        print("FAIL:", what); proc.kill(); sys.exit(1)
    print("ok:", what)

random.seed(1)
rows = []
for _ in range(60):
    x1, x2 = random.random(), random.random()
    rows.append({"x1": x1, "x2": x2, "g": random.choice(["a", "b"]), "y": 3 * x1 + x2 + random.gauss(0, 0.3),
                 "label": "yes" if x1 + random.gauss(0, 0.2) > 0.5 else "no"})
init = call("initialize", {"protocolVersion": "2025-06-18", "capabilities": {}, "clientInfo": {"name": "test", "version": "0"}})
check(init["result"]["serverInfo"]["name"] == "bartmachine", "initialize")
call("notifications/initialized", notify=True)
names = {t["name"] for t in call("tools/list")["result"]["tools"]}
check({"fit_model", "predict", "variable_importance", "variable_selection", "convergence_diagnostics", "partial_dependence",
       "cross_validate", "save_model", "load_model", "list_models"} <= names, "tools/list has every tool")
regression = [{k: r[k] for k in ("x1", "x2", "g", "y")} for r in rows]
err, fit = tool("fit_model", data=regression, response="y", num_trees=10, num_chains=2, num_burn_in=50, num_samples=200)
check(not err and fit["task"] == "regression" and fit["n"] == 60, "fit_model regression")
err, p = tool("predict", model_id=fit["model_id"], data=regression[:5], intervals="prediction")
check(not err and len(p["predictions"]) == 5 and all(q["pi_lower"] < q["prediction"] < q["pi_upper"] for q in p["predictions"]),
      "predict with prediction intervals")
err, p = tool("predict", model_id=fit["model_id"], data=regression[:5], intervals="credible", conf_level=0.9)
check(not err and "ci_lower" in p["predictions"][0], "predict with credible intervals")
with tempfile.TemporaryDirectory() as d:
    csv = os.path.join(d, "p.csv")
    err, p = tool("predict", model_id=fit["model_id"], data=regression, output_csv_path=csv)
    check(not err and p["rows"] == 60 and os.path.exists(csv), "predict to a CSV file")
    err, s = tool("save_model", model_id=fit["model_id"], path=os.path.join(d, "m.rds"))
    err2, loaded = tool("load_model", path=os.path.join(d, "m.rds"))
    check(not err and not err2 and loaded["training_rmse"] == fit["training_rmse"], "save_model and load_model")
err, imp = tool("variable_importance", model_id=fit["model_id"], num_replicates=2)
check(not err and imp["importance"][0]["predictor"] == "x1", "variable_importance ranks x1 first")
err, d = tool("convergence_diagnostics", model_id=fit["model_id"])
check(not err and "converged" in d and d["num_chains"] == 2, "convergence_diagnostics")
err, pd = tool("partial_dependence", model_id=fit["model_id"], predictor="x1")
pdv = [r["average_prediction"] for r in pd["partial_dependence"]]
check(not err and pdv[-1] > pdv[0], "partial_dependence rises with x1")
err, sel = tool("variable_selection", model_id=fit["model_id"], num_permutations=5, num_replicates=2)
check(not err and "selected_local" in sel, "variable_selection")
classification = [{k: r[k] for k in ("x1", "x2", "label")} for r in rows]
err, cfit = tool("fit_model", data=classification, response="label", num_trees=10, num_burn_in=50, num_samples=200)
check(not err and cfit["task"] == "classification" and cfit["target_level"] == "no", "fit_model classification")
err, p = tool("predict", model_id=cfit["model_id"], data=classification[:3])
check(not err and all(0 <= q["prediction"] <= 1 for q in p["predictions"]), "predict probabilities")
err, p = tool("predict", model_id=cfit["model_id"], data=classification[:3], type="class")
check(not err and all(q["prediction"] in ("yes", "no") for q in p["predictions"]), "predict classes")
three = [{"x1": r["x1"], "x2": r["x2"], "kind": ("low", "mid", "high")[min(2, int(3 * r["x1"]))]} for r in rows]
err, mfit = tool("fit_model", data=three, response="kind", num_trees=10, num_burn_in=50, num_samples=200)
check(not err and mfit["task"] == "multiclass" and sorted(mfit["classes"]) == ["high", "low", "mid"], "fit_model multiclass")
err, p = tool("predict", model_id=mfit["model_id"], data=three[:3])
check(not err and all(abs(sum(q.values()) - 1) < 1e-6 for q in p["predictions"]), "predict multiclass probabilities")  # 8 digits in the JSON
err, cv = tool("cross_validate", data=regression, response="y", k_folds=2, num_trees=10)
check(not err and cv["rmse"] > 0, "cross_validate")
err, msg = tool("predict", model_id="nope", data=regression[:1])
check(err and "unknown model_id" in msg, "an unknown model is a clear tool error")
err, msg = tool("predict", model_id=fit["model_id"], data=[{"x1": 0.5}])
check(err and "x2" in msg, "missing predictor columns are named")
err, msg = tool("fit_model", data=regression, response="nope")
check(err and "nope" in msg, "an unknown response is named")
ms = tool("list_models")[1]
check(len(ms) == 4, "list_models")  # regression, its reload, classification, multiclass
proc.stdin.close(); proc.wait(timeout=30)
print("RESULT mcp-test ok")
