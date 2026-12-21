#!/usr/bin/env python3
"""Tests of the bartMachine MCP server over stdio: python3 mcp/test_server.py (needs bartMachine >= 2.3.0 and jsonlite on R's library path,
e.g. R_LIBS=<library>). Starts the server, calls every tool, and checks the answers; exits 1 on the first failure."""
import json, os, random, subprocess, sys, tempfile

here = os.path.dirname(os.path.abspath(__file__))
# as an MCP client starts it: the server installed with the package (bartMachine >= 2.3.0); MCP_TEST_SCRIPT=<file> tests a script instead
command = ["Rscript", os.environ["MCP_TEST_SCRIPT"]] if os.environ.get("MCP_TEST_SCRIPT") else ["Rscript", "-e", "bartMachine::mcp_serve()"]
proc = subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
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
       "cross_validate", "save_model", "load_model", "list_models", "fit_causal", "fit_survival", "fit_recurrent", "fit_hurdle",
       "hazard_ratio", "summarize_model", "importance_test", "linearity_test", "error_assumptions"} <= names, "tools/list has every tool")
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
    err, s = tool("save_model", model_id=fit["model_id"], path=os.path.join(d, "m.bart"))
    err2, loaded = tool("load_model", path=os.path.join(d, "m.bart"))
    err3, p1 = tool("predict", model_id=fit["model_id"], data=regression[:5])
    err4, p2 = tool("predict", model_id=loaded["model_id"], data=regression[:5])
    check(not err and s["format"] == "bart" and not err2 and loaded["kind"] == "regression" and not err3 and not err4
          and p1["predictions"] == p2["predictions"], "save_model and load_model in the engine's file predict the same")
    err, s = tool("save_model", model_id=fit["model_id"], path=os.path.join(d, "m.rds"), format="rds")
    err2, msg = tool("load_model", path=os.path.join(d, "m.rds"))
    check(not err and err2 and "allow_rds" in msg, "an RDS file is refused without allow_rds")
    err, loaded_rds = tool("load_model", path=os.path.join(d, "m.rds"), allow_rds=True)
    check(not err and loaded_rds["training_rmse"] == fit["training_rmse"], "an RDS file loads with allow_rds")
err, s = tool("summarize_model", model_id=fit["model_id"])
check(not err and s["kind"] == "regression" and len(s["printed_summary"]) > 0 and s["summary"]["rmse"] == fit["training_rmse"]
      and s["inclusion"][0]["term"] == "x1", "summarize_model")
err, ea = tool("error_assumptions", model_id=fit["model_id"])
check(not err and 0 <= ea["normality_pval"] <= 1 and len(ea["residual_sd_by_fitted"]) > 1, "error_assumptions")
err, it = tool("importance_test", model_id=fit["model_id"], predictors=["x1"], num_permutations=5)
check(not err and 0 < it["pval"] <= 1, "importance_test")
err, lt = tool("linearity_test", data=regression, response="y", predictors=["x1", "x2"], num_permutations=5)
check(not err and 0 < lt["pval"] <= 1, "linearity_test")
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
err, tfit = tool("fit_model", data=three, response="kind", num_trees=10, num_burn_in=50, num_samples=100, tune=True, k_folds=2)
check(not err and tfit["task"] == "multiclass", "fit_model multiclass with tune")
with tempfile.TemporaryDirectory() as d:
    err, s = tool("save_model", model_id=cfit["model_id"], path=os.path.join(d, "c.bart"))
    err2, cl = tool("load_model", path=os.path.join(d, "c.bart"))
    err3, p = tool("predict", model_id=cl["model_id"], data=classification[:3], type="class")
    check(not err and s["class_labels"] == ["no", "yes"] and not err2 and cl["target_level"] == "no" and not err3
          and all(q["prediction"] in ("yes", "no") for q in p["predictions"]), "a binary model keeps its labels through the file")
# the models of 2.3.0
causal_rows = []
for r in rows:
    z = 1 if random.random() < 0.3 + 0.4 * r["x1"] else 0
    causal_rows.append({"x1": r["x1"], "x2": r["x2"], "z": z, "y": r["y"] + z * (1 + 2 * r["x2"])})
err, cz = tool("fit_causal", data=causal_rows, response="y", treatment="z", num_trees=10, num_burn_in=50, num_samples=200)
check(not err and cz["kind"] == "causal" and len(cz["estimates"]) == 3, "fit_causal gives ATE, ATT and ATC")
err, p = tool("predict", model_id=cz["model_id"], data=[{k: r[k] for k in ("x1", "x2")} for r in causal_rows[:4]])
check(not err and len(p["predictions"]) == 4 and "estimate" in p["predictions"][0], "predict a causal model: effects at new rows")
err, bz = tool("fit_causal", data=causal_rows, response="y", treatment="z", method="bcf", num_trees=10, num_burn_in=50, num_samples=200)
check(not err and bz["method"] == "bcf", "fit_causal with method bcf")
surv_rows = []
for r in rows:
    t = 1 + int(random.expovariate(0.1 + 0.3 * r["x1"]) * 3)
    c = random.randint(5, 25)
    surv_rows.append({"x1": r["x1"], "x2": r["x2"], "time": min(t, c), "event": 1 if t <= c else 0,
                      "cause": 0 if t > c else (1 if r["x2"] > 0.5 else 2)})
plain = [{k: r[k] for k in ("x1", "x2", "time", "event")} for r in surv_rows]
err, sv = tool("fit_survival", data=plain, time="time", event="event", num_time_points=8, num_trees=10, num_burn_in=50, num_samples=200)
check(not err and sv["kind"] == "survival", "fit_survival")
new_x = [{"x1": 0.1, "x2": 0.5}, {"x1": 0.9, "x2": 0.5}]
err, p = tool("predict", model_id=sv["model_id"], data=new_x)
check(not err and len(p["survival"]) == 2 and len(p["survival"][0]) == len(p["times"]) and "median_survival" in p, "predict survival curves")
err, hr = tool("hazard_ratio", model_id=sv["model_id"], data_1=new_x[1:], data_0=new_x[:1])
check(not err and hr["hazard_ratio"][-1]["time"] == "average", "hazard_ratio")
cr = [{k: r[k] for k in ("x1", "x2", "time", "cause")} for r in surv_rows]
err, crf = tool("fit_survival", data=cr, time="time", event="cause", num_time_points=8, num_trees=10, num_burn_in=50, num_samples=200)
err2, p = tool("predict", model_id=crf["model_id"], data=new_x)
check(not err and crf["kind"] == "competing_risks" and not err2 and set(p["incidence"]) == {"cause_1", "cause_2"}, "competing risks")
rec_rows, histories = [], []
for r in rows:
    end = random.randint(10, 20)
    histories.append([t for t in range(1, end + 1) if random.random() < 0.05 + 0.2 * r["x1"]])
    rec_rows.append({"x1": r["x1"], "x2": r["x2"], "end": end})
err, rc = tool("fit_recurrent", data=rec_rows, end_time="end", event_times=histories, num_trees=10, num_burn_in=50, num_samples=200)
check(not err and rc["kind"] == "recurrent", "fit_recurrent")
err, p = tool("predict", model_id=rc["model_id"], data=rec_rows[:3], end_time="end", event_times=histories[:3])
check(not err and len(p["predictions"]) == 3, "predict recurrent events")
hurdle_rows = [{"x1": r["x1"], "x2": r["x2"], "spend": 0 if random.random() > r["x1"] else round(2 + 3 * r["x2"] + random.random(), 3)}
               for r in rows]
err, hd = tool("fit_hurdle", data=hurdle_rows, response="spend", num_trees=10, num_burn_in=50, num_samples=200)
err2, p = tool("predict", model_id=hd["model_id"], data=hurdle_rows[:3])
check(not err and hd["kind"] == "hurdle" and not err2 and all(0 <= q["prob_zero"] <= 1 for q in p["predictions"]), "fit_hurdle and predict")
with tempfile.TemporaryDirectory() as d:
    ok = True
    for m in (cz, sv, hd):
        e1, _ = tool("save_model", model_id=m["model_id"], path=os.path.join(d, m["model_id"] + ".bart"))
        e2, back = tool("load_model", path=os.path.join(d, m["model_id"] + ".bart"))
        ok = ok and not e1 and not e2 and back["kind"] == m["kind"]
    check(ok, "causal, survival and hurdle models through the engine's file")
aft_rows = []
for r in rows:
    log_t, log_c = 1 + r["x1"] + random.gauss(0, 0.3), random.uniform(0.5, 2.5)
    aft_rows.append({"x1": r["x1"], "x2": r["x2"], "log_time": min(log_t, log_c), "cens": log_t > log_c})
err, af = tool("fit_model", data=aft_rows, response="log_time", censored_column="cens", num_trees=10, num_burn_in=50, num_samples=200)
err2, p = tool("predict", model_id=af["model_id"], data=new_x, times=[1, 2, 4, 8])
check(not err and af.get("censored") and not err2 and len(p["survival"][0]) == 4, "censored regression and survival curves")
ordinal = [{"x1": r["x1"], "x2": r["x2"], "grade": ("C", "B", "A")[min(2, int(3 * r["x1"]))]} for r in rows]
err, of = tool("fit_model", data=ordinal, response="grade", ordered_levels=["C", "B", "A"], num_trees=10, num_burn_in=50, num_samples=200)
err2, p = tool("predict", model_id=of["model_id"], data=ordinal[:3])
check(not err and of["task"] == "ordinal" and of["classes"] == ["C", "B", "A"] and not err2 and len(p["predictions"][0]) == 3,
      "ordinal model")
err, msg = tool("hazard_ratio", model_id=fit["model_id"], data_1=regression[:1], data_0=regression[:1])
check(err and "survival" in msg, "a tool used on the wrong kind of model says which kinds it takes")
err, cv = tool("cross_validate", data=regression, response="y", k_folds=2, num_trees=10)
check(not err and cv["rmse"] > 0, "cross_validate")
err, msg = tool("predict", model_id="nope", data=regression[:1])
check(err and "unknown model_id" in msg, "an unknown model is a clear tool error")
err, msg = tool("predict", model_id=fit["model_id"], data=[{"x1": 0.5}])
check(err and "x2" in msg, "missing predictor columns are named")
err, msg = tool("fit_model", data=regression, response="nope")
check(err and "nope" in msg, "an unknown response is named")
ms = tool("list_models")[1]
check(len(ms) >= 15 and all("kind" in m for m in ms), "list_models")
proc.stdin.close(); proc.wait(timeout=30)
print("RESULT mcp-test ok")
