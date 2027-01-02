#!/usr/bin/env python3
"""Tests of a bartMachine MCP server over stdio: starts it, calls every tool, and checks the answers; exits 1 on the first failure.

  python3 mcp/test_server.py                             the R server (needs bartMachine >= 2.4.0 and jsonlite on R's library path, e.g.
                                                         R_LIBS=<library>); MCP_TEST_SCRIPT=<file> tests a script instead
  python3 mcp/test_server.py COMMAND [ARGUMENT...]       the server that COMMAND starts: bartmachine-mcp, node mcp/javascript/bin/bartmachine-mcp.js

What only the R server has is tested there, and elsewhere that the server says so. mcp/test_servers.sh tests all three servers."""
import base64, json, math, os, random, re, shutil, struct, subprocess, sys, tempfile, zlib

# as an MCP client starts it: the server installed with the package (bartMachine >= 2.4.0); MCP_TEST_SCRIPT=<file> tests a script instead
command = sys.argv[1:] or (["Rscript", os.environ["MCP_TEST_SCRIPT"]] if os.environ.get("MCP_TEST_SCRIPT") else ["Rscript", "-e", "bartMachine::mcp_serve()"])
proc = subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True, encoding="utf-8")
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

def content_of(name, **arguments):
    result = call("tools/call", {"name": name, "arguments": arguments})["result"]
    return result["isError"], result["content"]

def png_size(data):
    """Width and height of a PNG file, after reading all of it: checksums, compressed pixels, and that it is no empty picture"""
    assert data[:8] == b"\x89PNG\r\n\x1a\n", "not a PNG file"
    at, pixels, kind = 8, b"", None
    while kind != b"IEND":
        length, kind = struct.unpack(">I4s", data[at:at + 8])
        body = data[at + 8:at + 8 + length]
        assert struct.unpack(">I", data[at + 8 + length:at + 12 + length])[0] == zlib.crc32(kind + body), "a wrong checksum"
        if kind == b"IHDR":
            width, height, bits, color, _, _, interlaced = struct.unpack(">IIBBBBB", body)
        if kind == b"IDAT":
            pixels += body
        at += 12 + length
    assert at == len(data) and not interlaced
    rows = zlib.decompress(pixels)
    assert len(rows) == height * (1 + (width * bits * {0: 1, 2: 3, 3: 1, 4: 2, 6: 4}[color] + 7) // 8), "pixels are missing"
    assert len(set(rows)) > 10, "an empty picture"
    return width, height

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
tool_definitions = {t["name"]: t for t in call("tools/list")["result"]["tools"]}
names = set(tool_definitions)
check({"fit_model", "predict", "variable_importance", "variable_selection", "convergence_diagnostics", "partial_dependence",
       "cross_validate", "save_model", "load_model", "list_models", "fit_causal", "fit_survival", "fit_recurrent", "fit_hurdle", "fit_count",
       "hazard_ratio", "summarize_model", "importance_test", "error_assumptions", "error_density", "linearity_test",
       "check_assumption_homoskedasticity", "check_assumption_independence", "check_calibration", "log_predictive_density", "check_posterior_predictive",
       "check_survival_predictions", "check_causal_assumptions", "check_systematic_error_regions", "check_extrapolation"} <= names, "tools/list has every tool")
# only R reads RDS files, whatever else the other servers get
R_SERVER = "allow_rds" in tool_definitions["load_model"]["inputSchema"]["properties"]

def only_in_r(name, what, **arguments):
    err, msg = tool(name, **arguments)
    check(err and "R server" in msg, f"{what}: only in the R server, and this one says so")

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
    rds = os.path.join(d, "m.rds")
    if R_SERVER:
        err, s = tool("save_model", model_id=fit["model_id"], path=rds, format="rds")
        err2, msg = tool("load_model", path=rds)
        check(not err and err2 and "allow_rds" in msg, "an RDS file is refused without allow_rds")
        err, loaded_rds = tool("load_model", path=rds, allow_rds=True)
        check(not err and loaded_rds["training_rmse"] == fit["training_rmse"], "an RDS file loads with allow_rds")
        count = tool("fit_count", data=[{"x": i % 7, "y": i % 3} for i in range(40)], response="y", num_trees=5, num_burn_in=20, num_samples=20)[1]
        tool("save_model", model_id=count["model_id"], path=rds, format="rds")
        err, loaded_count = tool("load_model", path=rds, allow_rds=True)
        check(not err and loaded_count["kind"] == "count", "the RDS file of a count model loads")
    else:
        only_in_r("save_model", "RDS files", model_id=fit["model_id"], path=rds, format="rds")
        with open(rds, "wb") as f:
            f.write(b"\x1f\x8b something else")
        only_in_r("load_model", "reading RDS files", path=rds)
        only_in_r("load_model", "allow_rds", path=rds, allow_rds=True)
err, s = tool("summarize_model", model_id=fit["model_id"])
check(not err and s["kind"] == "regression" and len(s["printed_summary"]) > 0 and s["summary"]["rmse"] == fit["training_rmse"]
      and s["inclusion"][0]["term"] == "x1", "summarize_model")
err, ht = tool("check_assumption_homoskedasticity", model_id=fit["model_id"], num_permutations=9)
check(not err and [t["test"] for t in ht["tests"]] == ["breusch_pagan", "white", "bart"] and all(0 < t["p_value"] <= 1 for t in ht["tests"]),
      "check_assumption_homoskedasticity")
err, ht = tool("check_assumption_homoskedasticity", model_id=fit["model_id"], tests=["white"])
check(not err and [t["test"] for t in ht["tests"]] == ["white"], "check_assumption_homoskedasticity with one test")
err, msg = tool("check_assumption_homoskedasticity", model_id=fit["model_id"], tests=["levene"])
check(err and "breusch_pagan" in msg, "an unknown test is an error that names the ones there are")
# groups of 6 rows given as labels, and an order
err, it = tool("check_assumption_independence", model_id=fit["model_id"], groups=[i // 6 for i in range(60)], order=list(range(60)))
check(not err and {t["structure"] for t in it["tests"]} == {"order", "groups"} and all(0 < t["p_value"] <= 1 for t in it["tests"]),
      "check_assumption_independence")
err, it = tool("check_assumption_independence", model_id=fit["model_id"], order="x2", groups="g", coordinates=["x1", "x2"], max_lag=3, k_neighbors=4)
check(not err and [t["test"] for t in it["tests"]] == ["ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i", "bart_coordinates"]
      and it["tests"][0]["df"] == 3, "check_assumption_independence along columns of the training data")
err, it = tool("check_assumption_independence", model_id=fit["model_id"], coordinates=[[r["x1"], r["x2"]] for r in rows], k_neighbors=4)
check(not err and it["tests"][0]["test"] == "morans_i", "check_assumption_independence with a place per row")
for what, wrong, says in (("no structure", {}, "order, groups or coordinates"), ("an unknown column", dict(order="nope"), "nope"), ("an order of texts", dict(order="g"), "numeric"),
                          ("too few values", dict(groups=[1, 2]), "60"), ("too many neighbours", dict(coordinates=["x1"], k_neighbors=60), "k_neighbors")):
    err, msg = tool("check_assumption_independence", model_id=fit["model_id"], **wrong)
    check(err and says in msg, f"check_assumption_independence with {what} is an error that says so")
err, ea = tool("error_assumptions", model_id=fit["model_id"])
check(not err and 0 <= ea["normality_pval"] <= 1 and len(ea["residual_sd_by_fitted"]) > 1, "error_assumptions")
err, it = tool("importance_test", model_id=fit["model_id"], predictors=["x1"], num_permutations=5)
check(not err and 0 < it["pval"] <= 1, "importance_test")
err, lt = tool("linearity_test", data=regression, response="y", predictors=["x1", "x2"], num_permutations=5)
check(not err and 0 < lt["pval"] <= 1, "linearity_test")
curved = [{"x1": r["x1"], "g": r["g"], "y": (r["x1"] - 0.5) ** 2} for r in rows]
err, lt = tool("linearity_test", data=curved, response="y", num_permutations=19)
check(not err and abs(lt["pval"] - 0.05) < 1e-9 and lt["observed_error_estimate"] > 0.5, "linearity_test rejects a parabola")
err, msg = tool("linearity_test", data=regression, response="g")
check(err and "response" in msg, "linearity_test refuses a response of texts")
err, msg = tool("linearity_test", data=[dict(r, y=None) if i == 3 else r for i, r in enumerate(regression)], response="y")
check(err and "missing" in msg, "linearity_test refuses missing responses")
err, msg = tool("linearity_test", data=[dict(r, x1=None) if i == 3 else r for i, r in enumerate(regression)], response="y")
check(err and "missing" in msg, "linearity_test refuses missing predictors")
err, msg = tool("linearity_test", data=regression, response="y", num_permutations=0)
check(err, "linearity_test needs a permutation")
err, imp = tool("variable_importance", model_id=fit["model_id"], num_replicates=2)
check(not err and imp["importance"][0]["predictor"] == "x1", "variable_importance ranks x1 first")
err, d = tool("convergence_diagnostics", model_id=fit["model_id"])
check(not err and "converged" in d and d["num_chains"] == 2 and d["draws_per_chain"] == 100, "convergence_diagnostics")
lines = d["diagnostics"]
check([q["quantity"] for q in lines[:4]] == ["sigsq", "num_leaves", "f(x_1)", "f(x_2)"] and len(lines) == 20
      and all(q["quantity"] == f"f(x_{q['row']})" for q in lines[2:]) and all(q["rhat"] > 0.9 and q["geweke_z_max"] >= 0 for q in lines)
      and all(q["flag"] == (q["rhat"] > d["rhat_threshold"]) and q["geweke_flag"] == (q["geweke_z_max"] > 1.96) for q in lines)
      and d["max_rhat"] >= max(q["rhat"] for q in lines), "convergence_diagnostics checks sigma^2, the leaves and f(x), with Geweke's z")
check(d["advice"] == "converged" if d["converged"] else "held-out error" in d["advice"] and "refit" not in d["advice"], "convergence_diagnostics advises held-out errors, no longer burn-in")
err, pd = tool("partial_dependence", model_id=fit["model_id"], predictor="x1")
pdv = [r["average_prediction"] for r in pd["partial_dependence"]]
check(not err and pdv[-1] > pdv[0], "partial_dependence rises with x1")
err, sel = tool("variable_selection", model_id=fit["model_id"], num_permutations=5, num_replicates=2)
check(not err and "selected_local" in sel, "variable_selection")
# plots as images: only for plot = true, after the same numbers as without
PLOTS = {
    "summarize_model": ({}, (700, 700)),
    "variable_importance": (dict(num_replicates=2), (800, 600)),
    "variable_selection": (dict(num_permutations=5, num_replicates=2), (800, 800)),
    "importance_test": (dict(predictors=["x1"], num_permutations=5), (800, 600)),
    "error_assumptions": ({}, (700, 900)),
    "convergence_diagnostics": ({}, (1000, 750)),
    "partial_dependence": (dict(predictor="x1"), (800, 600)),
    "linearity_test": (dict(data=regression, response="y", predictors=["x1", "x2"], num_permutations=5), (800, 600)),
    "check_assumption_homoskedasticity": (dict(tests=["breusch_pagan"]), (800, 600)),
    "check_calibration": (dict(k_folds=3), (800, 690)),
    "check_posterior_predictive": (dict(statistics=["variance", "min", "max"]), (800, 690)),
    "check_systematic_error_regions": (dict(k_folds=3), (800, 600)),
    "check_extrapolation": (dict(data=regression[:5]), (800, 600)),
}
OTHER_PLOTS = {"check_survival_predictions", "check_causal_assumptions"}  # of other models, below
check({name for name, t in tool_definitions.items() if "plot" in t["inputSchema"]["properties"]} == set(PLOTS) | OTHER_PLOTS, "the tools that draw have the argument plot")
for name, (arguments, size) in PLOTS.items():
    if name != "linearity_test":
        arguments = dict(arguments, model_id=fit["model_id"])
    err, plain = content_of(name, **arguments)
    err2, off = content_of(name, plot=False, **arguments)
    err3, both = content_of(name, plot=True, **arguments)
    check(not err and not err2 and [c["type"] for c in plain] == ["text"] and off == plain, f"{name}: no image by default")
    check(not err3 and [c["type"] for c in both] == ["text", "image"] and both[0] == plain[0], f"{name}: with plot, an image after the same numbers")
    image = base64.b64decode(both[1]["data"], validate=True)
    check(both[1]["mimeType"] == "image/png" and png_size(image) == size and len(image) < 300_000, f"{name}: a PNG file of {size[0]} x {size[1]} pixels")
    if os.environ.get("MCP_TEST_IMAGES"):  # a folder to look at them
        with open(os.path.join(os.environ["MCP_TEST_IMAGES"], f"{'r' if R_SERVER else os.path.basename(command[0])}-{name}.png"), "wb") as f:
            f.write(image)
err, msg = tool("summarize_model", model_id=loaded["model_id"], plot=True)
check(err and "training data" in msg, "a plot of the training data of a loaded model is an error that says so")
err, msg = tool("variable_importance", model_id=fit["model_id"], plot="yes")
check(err and "plot" in msg, "plot must be true or false")
classification = [{k: r[k] for k in ("x1", "x2", "label")} for r in rows]
err, cfit = tool("fit_model", data=classification, response="label", num_trees=10, num_burn_in=50, num_samples=200)
check(not err and cfit["task"] == "classification" and cfit["target_level"] == "no", "fit_model classification")
err, c = content_of("summarize_model", model_id=cfit["model_id"], plot=True)
check(err and len(c) == 1 and "plot" in c[0]["text"] and "regression" in c[0]["text"], "a plot that a kind of model does not have is an error that says so")
err, c = content_of("partial_dependence", model_id=cfit["model_id"], predictor="x1", plot=True)
check(not err and png_size(base64.b64decode(c[1]["data"])) == (800, 600), "a plot of a classification")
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
    err, again = tool("load_model", path=os.path.join(d, "c.bart"), class_labels=["no", "yes"])
    err2, why = tool("load_model", path=os.path.join(d, "c.bart"), class_labels=["yes", "no"])
    check(not err and again["target_level"] == "no" and err2, "class_labels that contradict the file are an error")
# the models of 2.3.0
causal_rows = []
for r in rows:
    z = 1 if random.random() < 0.3 + 0.4 * r["x1"] else 0
    causal_rows.append({"x1": r["x1"], "x2": r["x2"], "z": z, "y": r["y"] + z * (1 + 2 * r["x2"])})
err, cz = tool("fit_causal", data=causal_rows, response="y", treatment="z", num_trees=10, num_burn_in=50, num_samples=200)
check(not err and cz["kind"] == "causal" and len(cz["estimates"]) == 3, "fit_causal gives ATE, ATT and ATC")
with_sparse = [tool("fit_causal", data=causal_rows, response="y", treatment="z", num_trees=10, num_burn_in=50, num_samples=200, sparse=v)[1]["estimates"] for v in (False, True)]
check(cz["estimates"] == with_sparse[0] != with_sparse[1], "fit_causal has sparse false by default")
err, p = tool("predict", model_id=cz["model_id"], data=[{k: r[k] for k in ("x1", "x2")} for r in causal_rows[:4]])
check(not err and len(p["predictions"]) == 4 and "estimate" in p["predictions"][0], "predict a causal model: effects at new rows")
err, bz = tool("fit_causal", data=causal_rows, response="y", treatment="z", method="bcf", num_trees=10, num_burn_in=50, num_samples=200)
check(not err and bz["kind"] == "causal" and bz["method"] == "bcf" and [e["estimand"] for e in bz["estimates"]] == ["ATE", "ATT", "ATC"], "fit_causal with method bcf")
new_units = [{k: r[k] for k in ("x1", "x2")} for r in causal_rows[:4]]
err, p = tool("predict", model_id=bz["model_id"], data=new_units)
check(not err and all(q["lower"] < q["estimate"] < q["upper"] and "mu_1" in q for q in p["predictions"]), "predict a Bayesian causal forest")
err, msg = tool("fit_causal", data=causal_rows, response="y", treatment="z", method="bcf", propensity=False)
check(err and "propensity" in msg, "a Bayesian causal forest needs the propensity score")
with tempfile.TemporaryDirectory() as d:
    err, s = tool("save_model", model_id=bz["model_id"], path=os.path.join(d, "bcf.bart"))
    err2, back = tool("load_model", path=os.path.join(d, "bcf.bart"))
    check(not err and "kind bcf" in s["note"] and not err2 and back["kind"] == "bcf" and back["ate_lower"] < back["ate"] < back["ate_upper"], "a Bayesian causal forest through its file")
    err, p2 = tool("predict", model_id=back["model_id"], data=new_units)  # without a column of propensity scores, which the model estimates
    check(not err and [q["cate"] for q in p2["predictions"]] == [q["estimate"] for q in p["predictions"]] and "ate" in p2, "a loaded Bayesian causal forest predicts the same")
    check(back["covariates"] == ["x1", "x2"], "the propensity score is no covariate of a loaded Bayesian causal forest")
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
err, c = tool("check_survival_predictions", model_id=sv["model_id"], times=[3, 6], k_folds=2)  # R's $ would take times for time, which is for data only
check(not err and c["brier"], "check_survival_predictions with times alone")
check(len(p["average_survival"]) == len(p["times"]) and "average_rmst" in p and all(name in tool_definitions["predict"]["description"] for name in ("average_survival", "average_incidence")),
      "the average curve, which predict's description names")
err, hr = tool("hazard_ratio", model_id=sv["model_id"], data_1=new_x[1:], data_0=new_x[:1])
check(not err and hr["hazard_ratio"][-1]["time"] == "average", "hazard_ratio")
cr = [{k: r[k] for k in ("x1", "x2", "time", "cause")} for r in surv_rows]
err, crf = tool("fit_survival", data=cr, time="time", event="cause", num_time_points=8, num_trees=10, num_burn_in=50, num_samples=200)
err2, p = tool("predict", model_id=crf["model_id"], data=new_x)
check(not err and crf["kind"] == "competing_risks" and not err2 and set(p["incidence"]) == {"cause_1", "cause_2"}, "competing risks")
with tempfile.TemporaryDirectory() as d:
    for m, columns in ((sv, []), (crf, ["incidence_cause_1", "incidence_cause_2"])):
        csv = os.path.join(d, m["model_id"] + ".csv")
        err, all_of_it = tool("predict", model_id=m["model_id"], data=new_x)
        err2, q = tool("predict", model_id=m["model_id"], data=new_x, output_csv_path=csv)
        lines = [line.replace('"', "").split(",") for line in open(csv, encoding="utf-8").read().splitlines()]
        last = dict(zip(lines[0], lines[-1]))
        check(not err and not err2 and lines[0] == ["row", "time", "survival", "survival_lower", "survival_upper", *columns] == q["columns"] and len(lines) == 1 + q["rows"] == 1 + 2 * len(all_of_it["times"])
              and last["row"] == "2" and abs(float(last["survival"]) - all_of_it["survival"][1][-1]) < 1e-6 and all(abs(float(last["incidence_" + c]) - v[1][-1]) < 1e-6 for c, v in all_of_it.get("incidence", {}).items())
              and "survival" not in q and q["average_survival"] == all_of_it["average_survival"] and ("average_incidence" in q) == bool(columns), f"the curves of a {m['kind']} model in a CSV file")
for name, t in tool_definitions.items():
    if "num_chains" in t["inputSchema"]["properties"]:
        check(("does not take this kind" in t["inputSchema"]["properties"]["num_chains"]["description"]) == (name != "fit_model"), f"{name}: whether convergence_diagnostics takes its models")
rec_rows, histories = [], []
for r in rows:
    end = random.randint(10, 20)
    histories.append([t for t in range(1, end + 1) if random.random() < 0.05 + 0.2 * r["x1"]])
    rec_rows.append({"x1": r["x1"], "x2": r["x2"], "end": end})
err, rc = tool("fit_recurrent", data=rec_rows, end_time="end", event_times=histories, num_trees=10, num_burn_in=50, num_samples=200)
check(not err and rc["kind"] == "recurrent", "fit_recurrent")
err, p = tool("predict", model_id=rc["model_id"], data=rec_rows[:3], end_time="end", event_times=histories[:3])
check(not err and len(p["predictions"]) == 3, "predict recurrent events")
ends = {}
for rec in p["records"]:
    ends.setdefault(rec["subject"], []).append(rec["time"])
check([t[-1] for _, t in sorted(ends.items())] == [r["end"] for r in rec_rows[:3]] and all(t == sorted(set(t)) for t in ends.values()),
      "the records' times increase up to each row's end of follow-up")  # an index into the grid that is off by one fails here
hurdle_rows = [{"x1": r["x1"], "x2": r["x2"], "spend": 0 if random.random() > r["x1"] else round(2 + 3 * r["x2"] + random.random(), 3)}
               for r in rows]
err, hd = tool("fit_hurdle", data=hurdle_rows, response="spend", num_trees=10, num_burn_in=50, num_samples=200)
err2, p = tool("predict", model_id=hd["model_id"], data=hurdle_rows[:3])
check(not err and hd["kind"] == "hurdle" and not err2 and all(0 <= q["prob_zero"] <= 1 for q in p["predictions"]), "fit_hurdle and predict")
counting = random.Random(8)  # of its own, so that the data below stay as they were
count_rows = [{"x1": r["x1"], "x2": r["x2"], "hours": h, "calls": sum(counting.random() < 0.05 for _ in range(int(20 * h * (0.5 + 4 * r["x1"]))))}
              for r in rows for h in [round(counting.uniform(0.5, 4), 2)]]
err, ct = tool("fit_count", data=count_rows, response="calls", exposure_column="hours", family="negative_binomial", num_trees=10, num_burn_in=50, num_samples=200)
err2, p = tool("predict", model_id=ct["model_id"], data=count_rows[:3], exposure_column="hours")
err3, rate = tool("predict", model_id=ct["model_id"], data=count_rows[:3])
check(not err and ct["kind"] == "count" and ct["family"] == "negative_binomial" and ct["dispersion_lower"] < ct["dispersion"] < ct["dispersion_upper"]
      and "hours" not in ct["covariates"], "fit_count")
check(not err2 and not err3 and all(q["pi_lower"] <= q["y_hat"] <= q["pi_upper"] and 0 <= q["prob_zero"] <= 1 and abs(q["y_hat"] - r["hours"] * one["y_hat"]) < 1e-3 * q["y_hat"]
                                    for q, one, r in zip(p["predictions"], rate["predictions"], count_rows)) and "exposure of 1" in rate["prediction_is"],
      "the expected counts are the exposures times the rates")
err, msg = tool("fit_count", data=[{**r, "calls": r["calls"] + 0.5} for r in count_rows], response="calls")
check(err and "whole numbers" in msg, "counts must be whole numbers")
err, msg = tool("fit_count", data=count_rows, response="calls", q=0.8)
check(err and ("error variance" if R_SERVER else "q") in msg, "a count model has no error variance")
err, msg = tool("predict", model_id=hd["model_id"], data=count_rows[:3], exposure_column="hours")
check(R_SERVER or (err and "exposure_column is for count models" in msg), "exposures are for counts")
err, lo = tool("fit_model", data=[{"x1": r["x1"], "kind": ("low", "mid", "high")[min(2, int(3 * r["x1"]))]} for r in rows], response="kind", multiclass_method="logit",
               num_trees=10, num_burn_in=50, num_samples=100)
err2, p = tool("predict", model_id=lo["model_id"], data=rows[:3])
check(not err and not err2 and lo["multiclass_method"] == "logit" and all(abs(sum(q.values()) - 1) < 1e-3 for q in p["predictions"]), "a multinomial logistic model")
with tempfile.TemporaryDirectory() as d:
    ok = True
    for m in (cz, sv, hd, ct, lo):
        e1, _ = tool("save_model", model_id=m["model_id"], path=os.path.join(d, m["model_id"] + ".bart"))
        e2, back = tool("load_model", path=os.path.join(d, m["model_id"] + ".bart"))
        ok = ok and not e1 and not e2 and back["kind"] == m["kind"]
    check(ok, "causal, survival, hurdle, count and logit models through the engine's file")
aft_rows = []
for r in rows:
    log_t, log_c = 1 + r["x1"] + random.gauss(0, 0.3), random.uniform(0.5, 2.5)
    aft_rows.append({"x1": r["x1"], "x2": r["x2"], "log_time": min(log_t, log_c), "cens": log_t > log_c})
ordinal = [{"x1": r["x1"], "x2": r["x2"], "grade": ("C", "B", "A")[min(2, int(3 * r["x1"]))]} for r in rows]
SMALL = dict(num_trees=10, num_burn_in=50, num_samples=200)
err, af = tool("fit_model", data=aft_rows, response="log_time", censored_column="cens", **SMALL)
err2, p = tool("predict", model_id=af["model_id"], data=new_x, times=[1, 2, 4, 8])
check(not err and af.get("censored") and not err2 and len(p["survival"][0]) == 4 and all(a >= b for s in p["survival"] for a, b in zip(s, s[1:])), "censored regression and survival curves")
err, p = tool("predict", model_id=af["model_id"], data=new_x, times=[1, 2, 4], rmst_horizon=3, conf_level=0.8)
check(not err and p["rmst_horizon"] == 3 and all(q["estimate"] <= 3 for q in p["rmst"]), "survival curves with a horizon")
err, msg = tool("predict", model_id=fit["model_id"], data=regression[:1], times=[1, 2])
check(err and "censored" in msg, "survival curves need a censored regression")
upper = [dict(r, up=r["log_time"] + (0.5 if r["cens"] else 0)) for r in aft_rows]
err, uf = tool("fit_model", data=[{k: r[k] for k in ("x1", "x2", "log_time", "up")} for r in upper], response="log_time", upper_column="up", **SMALL)
check(not err and uf.get("censored") and uf["predictors"] == ["x1", "x2"], "interval censoring, whose column is no predictor")
err, msg = tool("fit_model", data=upper, response="log_time", upper_column="up", censored_column="cens", **SMALL)
check(err, "censored_column and upper_column together are an error")
err, vf = tool("fit_model", data=regression, response="y", heteroskedastic=True, **SMALL)
err2, p = tool("predict", model_id=vf["model_id"], data=regression[:5], intervals="prediction")
check(not err and not err2 and all(q["pi_lower"] < q["prediction"] < q["pi_upper"] for q in p["predictions"]), "heteroskedastic noise")
err, about = tool("summarize_model", model_id=vf["model_id"])
noise = ("noise_sd_min", "noise_sd_median", "noise_sd_max")
check(not err and "sigma_estimate" not in vf and 0 < vf[noise[0]] < vf[noise[1]] < vf[noise[2]] and all(abs(about["summary"][name] - vf[name]) < 1e-6 * vf[name] for name in noise)
      and about["summary"].get("sigsq_mean") is None and "noise sd s(x) over " in about["printed_summary"], "the summary of a model with heteroskedastic noise gives its noise, not its constant sigma^2")
err, narrow = tool("fit_model", data=regression, response="y", heteroskedastic=True, variance_prior_sd=0.3, **SMALL)
err2, msg = tool("fit_model", data=regression, response="y", variance_prior_sd=0.3, **SMALL)
err3, msg3 = tool("cross_validate", data=regression, response="y", k_folds=2, num_trees=10, variance_prior_sd=0.3)
check(not err and narrow["training_rmse"] != vf["training_rmse"] and err2 and err3 and "needs heteroskedastic" in msg and "needs heteroskedastic" in msg3,
      "the prior of the heteroskedastic noise")
err, tuned = tool("fit_model", data=regression, response="y", heteroskedastic=True, tune=True, k_folds=2, **SMALL)
check(not err and tuned["num_trees"] == SMALL["num_trees"], "tune of a model with heteroskedastic noise")
err, ea = tool("error_assumptions", model_id=vf["model_id"])
err2, msg = tool("check_assumption_homoskedasticity", model_id=vf["model_id"])
check(not err and 0 <= ea["normality_pval"] <= 1 and err2 and "heteroskedastic" in msg, "which checks a model with heteroskedastic noise has")
err, df = tool("fit_model", data=regression, response="y", nonparametric_errors=True, error_prior={"nu": 5, "max_clusters": 8}, **SMALL)
err2, p = tool("predict", model_id=df["model_id"], data=regression[:5], intervals="prediction")
check(not err and not err2 and df["nonparametric_errors"] is True and df["mean_num_clusters"] >= 1 and all(q["pi_lower"] < q["prediction"] < q["pi_upper"] for q in p["predictions"]),
      "nonparametric errors")
err, ed = tool("error_density", model_id=df["model_id"])
err2, at = tool("error_density", model_id=df["model_id"], grid=[-1, 0, 1], conf_level=0.8)
check(not err and not err2 and len(ed["density"]) == 21 and [q["error"] for q in at["density"]] == [-1, 0, 1] and abs(ed["error_sd"] - df["sigma_estimate"]) < 1e-3 * ed["error_sd"]
      and all(0 <= q["lower"] <= q["upper"] for q in ed["density"] + at["density"]), "error_density gives the density of the errors")
err, msg = tool("error_density", model_id=vf["model_id"])
err2, msg2 = tool("error_assumptions", model_id=df["model_id"])
check(err and "nonparametric_errors" in msg and err2 and "does not assume normal errors" in msg2, "which checks a model with nonparametric errors has")
for more, says in ((dict(heteroskedastic=True), "heteroskedastic"), (dict(random_intercepts="g"), "random_intercepts"), (dict(error_prior={"nu": 2}), "above 2"),
                   (dict(error_prior={"df": 2}), "df"), (dict(nonparametric_errors=False, error_prior={"nu": 5}), "nonparametric_errors"), (dict(tune=True, k_folds=2), "nonparametric_errors")):
    err, msg = tool("fit_model", **{**dict(data=regression, response="y", nonparametric_errors=True), **{k: v for k, v in SMALL.items() if not (k == "num_trees" and "tune" in more)}, **more})
    check(err and says in msg, f"nonparametric errors refuse {more}")
err, lf = tool("fit_model", data=regression, response="y", linear_covariates=["x2"], random_intercepts="g", **SMALL)
err2, s = tool("summarize_model", model_id=lf["model_id"])
check(not err and lf["kind"] == "regression" and not err2 and s["summary"]["num_trees"] == 10 and s["inclusion"], "a linear part and random intercepts")
check({"x2", "g"} <= set(lf["predictors"]) and lf["num_predictors"] == len(lf["predictors"]), "the columns of the linear part and of the groups are listed")
err, p = tool("predict", model_id=lf["model_id"], data=regression[:5], intervals="credible")
check(not err and all(q["ci_lower"] < q["prediction"] < q["ci_upper"] for q in p["predictions"]), "predict with a linear part and random intercepts")
err, msg = tool("predict", model_id=lf["model_id"], data=[{k: v for k, v in r.items() if k != "g"} for r in regression[:5]])
check(err and "g" in msg, "new data without the column of the groups are an error")
for parts in (dict(linear_covariates=["x2"]), dict(random_intercepts="g"), dict(linear_covariates=["x2"], random_intercepts="g")):
    with_parts = tool("fit_model", data=regression, response="y", num_chains=2, **parts, **SMALL)[1]["model_id"]
    err, d = tool("convergence_diagnostics", model_id=with_parts)
    check(not err and d["num_chains"] == 2 and [q["quantity"] for q in d["diagnostics"]][:4 if "random_intercepts" in parts else 3]
          == ["sigsq", "num_leaves"] + ["tau_sq"] * ("random_intercepts" in parts) + ["f(x_1)"] and d["max_rhat"] >= max(q["rhat"] for q in d["diagnostics"]), f"convergence_diagnostics with {' and '.join(parts)}")
    err, s = tool("summarize_model", model_id=with_parts)
    check(not err and s["summary"]["rhat_of"] == "f(x)" and max(q["rhat"] for q in d["diagnostics"] if q["quantity"].startswith("f(x")) <= s["summary"]["rhat"] <= d["max_rhat"],
          f"the rhat of summarize_model is of the whole f(x) with {' and '.join(parts)}")
err, p = tool("fit_model", data=[dict(r, g=i % 12) for i, r in enumerate(regression)], response="y", random_intercepts="g", **SMALL)
err2, q = tool("predict", model_id=p["model_id"], data=[dict(regression[0], g=11), dict(regression[0], g=99)])
check(not err and not err2 and len(q["predictions"]) == 2 and (R_SERVER or "99" in q["warnings"][0]),  # R's server writes its warnings to its log
      "numbers can be the groups of random intercepts, also one that is not in the training data")
err, msg = tool("fit_model", data=regression, response="y", linear_covariates=["x2"], tune=True)
check(err, "tune refuses a linear part")
# models of log(y): what is about the model is as of a model of the logarithms, and the predictions are on the scale of y
skewed = [{"x1": r["x1"], "x2": r["x2"], "g": r["g"], "pay": 1000 * math.exp(r["y"])} for r in rows]
logged = [{**{k: r[k] for k in ("x1", "x2", "g")}, "pay": math.log(r["pay"])} for r in skewed]
err, lg = tool("fit_model", data=skewed, response="pay", response_transform="log", num_chains=2, **SMALL)
err2, by_hand = tool("fit_model", data=logged, response="pay", num_chains=2, **SMALL)
check(not err and not err2 and lg["kind"] == "regression" and lg["response_transform"] == "log" and "log(y)" in lg["scale"] and "scale" not in by_hand, "fit_model with response_transform log")

def close(a, b):
    """The same numbers and texts, but for the notes and the sentence on the scale"""
    if isinstance(a, dict):
        own = {"scale", "note", "model_id", "response_transform", "printed_summary", "time_to_build", "normality_p_val", "zero_mean_p_val"}  # rounded for one, elsewhere than in R
        # Python's log() can differ from the engine's in the last bit, which changes the order of two draws that are nearly as far from the median: R-hat and the
        # effective sizes, which are of ranks, then differ in the fourth digit, and nothing else does
        of_ranks = {k for k in a.keys() & b.keys() - own if ("rhat" in k or "ess" in k) and isinstance(a[k], (int, float)) and isinstance(b[k], (int, float))}
        return (bool(a.keys() & b.keys() - own) and all(close(a[k], b[k]) for k in a.keys() & b.keys() - own - of_ranks)
                and all(abs(a[k] - b[k]) <= (0.002 if "rhat" in k else 0.02 * abs(b[k])) for k in of_ranks))
    if isinstance(a, list):
        return len(a) == len(b) and all(close(x, y) for x, y in zip(a, b))
    return a == b if isinstance(a, str) or a is None or b is None else abs(a - b) <= 1e-6 * max(1, abs(a))
check(close(lg, by_hand), "the summary of a model of log(y) is on the scale of log(y)")
LOG_TOOLS = {**{name: arguments for name, (arguments, _) in PLOTS.items()  # the last three have no numbers on the scale of log(y)
                if name not in ("linearity_test", "check_calibration", "check_posterior_predictive", "check_extrapolation")}, "check_assumption_homoskedasticity": dict(num_permutations=9),
             "check_assumption_independence": dict(order="x2", groups=[i // 6 for i in range(60)])}
for name, arguments in LOG_TOOLS.items():
    err, a = tool(name, model_id=lg["model_id"], **arguments)
    err2, b = tool(name, model_id=by_hand["model_id"], **arguments)
    if not (not err and not err2 and close(a, b)):
        print(json.dumps(a), json.dumps(b), sep="\n")
    check(not err and not err2 and close(a, b) and "log(y)" in a["scale"], f"{name} of a model of log(y) is about log(y), and says so")
    if name in PLOTS:
        err, c = content_of(name, model_id=lg["model_id"], plot=True, **arguments)
        check(not err and png_size(base64.b64decode(c[1]["data"])) == PLOTS[name][1], f"{name}: the plot of a model of log(y)")
err, p = tool("predict", model_id=lg["model_id"], data=skewed, intervals="prediction")
err2, q = tool("predict", model_id=by_hand["model_id"], data=skewed, intervals="prediction")
check(not err and not err2 and "scale of y" in p["prediction_is"]
      and all(abs(math.log(a[end]) - b[end]) < 1e-5 for a, b in zip(p["predictions"], q["predictions"]) for end in ("pi_lower", "pi_upper"))
      and all(math.exp(b["prediction"]) < a["prediction"] < a["pi_upper"] for a, b in zip(p["predictions"], q["predictions"])),
      "predict of a model of log(y): the mean and the prediction intervals of y, not of log(y)")  # the mean of y is above exp(the mean of log(y))
err, p = tool("predict", model_id=lg["model_id"], data=skewed, intervals="credible")
check(not err and all(a["ci_lower"] < a["prediction"] < a["ci_upper"] for a in p["predictions"]), "predict of a model of log(y): credible intervals of the mean of y")
err, cv = tool("cross_validate", data=skewed, response="pay", k_folds=3, num_trees=10, response_transform="log")
err2, cv0 = tool("cross_validate", data=skewed, response="pay", k_folds=3, num_trees=10, response_transform="none")
err3, cv1 = tool("cross_validate", data=skewed, response="pay", k_folds=3, num_trees=10)
check(not err and not err2 and not err3 and cv0 == cv1 and 0.3 < cv["rmse"] / cv0["rmse"] < 3 and cv["rmse"] != cv0["rmse"] and cv["scale"].startswith("y") and "scale" not in cv0,
      "cross_validate of a model of log(y): the errors are on the scale of y")
wild = dict(response="pay", response_transform="log", heteroskedastic=True, variance_prior_sd=10, num_trees=10)  # the prior lets the variance of the noise be anything
err, wm = tool("fit_model", data=skewed, seed=1, **wild)
err2, p = tool("predict", model_id=wm["model_id"], data=skewed)
err3, q = tool("predict", model_id=wm["model_id"], data=skewed, summarize_posterior_via="median")
err4, cv2 = tool("cross_validate", data=skewed, k_folds=3, **wild)
err5, cv3 = tool("cross_validate", data=skewed, k_folds=3, summarize_posterior_via="median", **wild)
said = re.compile(r"the predictions of [1-9]\d* rows are posterior means that a few extreme draws rule, so they can be far too large: use summarize_posterior_via median")
check(not any((err, err2, err3, err4, err5)) and all(len(r["warnings"]) == 1 and said.fullmatch(r["warnings"][0]) for r in (p, cv2)) and not any("warnings" in r for r in (q, cv3, cv, cv0)),
      "predict and cross_validate of a model of log(y) say once at how many rows a few draws rule the mean, and only then")
err, tl = tool("fit_model", data=skewed, response="pay", response_transform="log", tune=True, k_folds=2, **{k: v for k, v in SMALL.items() if k != "num_trees"})
err2, th = tool("fit_model", data=logged, response="pay", tune=True, k_folds=2, **{k: v for k, v in SMALL.items() if k != "num_trees"})
check(not err and not err2 and tl["response_transform"] == "log" and close(tl, th), "tune of a model of log(y) chooses as that of the logarithms")
err, lh = tool("fit_model", data=skewed, response="pay", response_transform="log", heteroskedastic=True, linear_covariates=["x2"], random_intercepts="g", **SMALL)
err2, ea = tool("error_assumptions", model_id=lh["model_id"])
err3, p = tool("predict", model_id=lh["model_id"], data=skewed[:5], intervals="prediction")
check(not err and not err2 and not err3 and lh["response_transform"] == "log" and lh["training_rmse"] < 2 and ea["residual_sd"] < 2
      and all(q["pi_lower"] < q["prediction"] < q["pi_upper"] and q["prediction"] > 500 for q in p["predictions"]),
      "a model of log(y) with a linear part, random intercepts and heteroskedastic noise")
err, msg = tool("check_assumption_homoskedasticity", model_id=lh["model_id"])
check(err and "heteroskedastic" in msg, "the additions to a model of log(y) are refused as those of a model of y")
with tempfile.TemporaryDirectory() as d:
    path = os.path.join(d, "log.bart")
    err, _ = tool("save_model", model_id=lg["model_id"], path=path)
    err2, back = tool("load_model", path=path)
    err3, p1 = tool("predict", model_id=lg["model_id"], data=skewed[:5], intervals="prediction")
    err4, p2 = tool("predict", model_id=back["model_id"], data=skewed[:5], intervals="prediction")
    check(not any((err, err2, err3, err4)) and back["response_transform"] == "log" and "log(y)" in back["scale"] and p1 == p2, "a model of log(y) through the engine's file")
    err, s = tool("summarize_model", model_id=back["model_id"])
    err2, _ = tool("error_assumptions", model_id=back["model_id"])
    check(not err and "log(y)" in s["scale"] and err2, "a loaded model of log(y) summarizes, and has no residuals")
three_kinds = [{"x1": r["x1"], "kind": ("low", "mid", "high")[min(2, int(3 * r["x1"]))]} for r in rows]
CENSORING = "response_transform log does not take censored_column or upper_column: give the logarithm of the response (and of the upper ends) instead"
CLASSES = "response_transform: only for a regression"
for what, says, arguments in (
        ("a response with zeros", "response_transform log needs a response above 0, but 1 of the 60 values are not; for a response with zeros use fit_hurdle",
         dict(data=[dict(r, pay=0 if i == 3 else r["pay"]) for i, r in enumerate(skewed)], response="pay")),
        ("negative responses", "response_transform log needs a response above 0, but 60 of the 60 values are not; for a response with zeros use fit_hurdle",
         dict(data=[dict(r, pay=-r["pay"]) for r in skewed], response="pay")),
        ("two classes", CLASSES, dict(data=[{"x1": r["x1"], "label": r["label"]} for r in rows], response="label")),
        ("a response of 0 and 1", CLASSES, dict(data=[{"x1": r["x1"], "b": int(r["label"] == "yes")} for r in rows], response="b"))):
    for name in ("fit_model", "cross_validate"):
        err, msg = tool(name, response_transform="log", **arguments)
        check(err and msg == f"Error: {says}", f"{name} with response_transform log refuses {what}")
for what, says, arguments in (
        ("three classes", CLASSES, dict(data=three_kinds, response="kind")),
        ("an ordinal response", CLASSES, dict(data=three_kinds, response="kind", ordered_levels=["low", "mid", "high"])),
        ("a censored response", CENSORING, dict(data=aft_rows, response="log_time", censored_column="cens")),
        ("an interval-censored response", CENSORING, dict(data=upper, response="log_time", upper_column="up")),
        ("a response with zeros, with tune", "response_transform log needs", dict(data=[dict(r, pay=0 if i == 3 else r["pay"]) for i, r in enumerate(skewed)], response="pay", tune=True))):
    err, msg = tool("fit_model", response_transform="log", **arguments)
    check(err and says in msg, f"fit_model with response_transform log refuses {what}")
err, msg = tool("fit_model", data=skewed, response="pay", response_transform="sqrt")
check(err and "response_transform must be one of none, log" in msg, "an unknown response_transform is an error that names the ones there are")
# quantile models: the check loss, a k of 5 unless one is given, no prediction intervals
err, qm = tool("fit_model", data=regression, response="y", quantile=0.8, num_chains=2, **SMALL)
err2, q5 = tool("fit_model", data=regression, response="y", quantile=0.8, k=5, num_chains=2, **SMALL)
err3, q2 = tool("fit_model", data=regression, response="y", quantile=0.8, k=2, num_chains=2, **SMALL)
check(not err and not err2 and not err3 and qm["kind"] == "regression" and qm["quantile"] == 0.8 and qm["k"] == 5 and q2["k"] == 2 and qm["training_check_loss"] > 0
      and 0.6 < qm["training_share_below"] < 1 and qm["training_check_loss"] == q5["training_check_loss"] != q2["training_check_loss"]
      and "training_rmse" not in qm and "sigma_estimate" not in qm, "fit_model with quantile: k is 5 by default, and 2 if 2 is given")
err, p = tool("predict", model_id=qm["model_id"], data=regression[:5], intervals="credible")
err2, m = tool("predict", model_id=fit["model_id"], data=regression[:5])
check(not err and not err2 and all(a["ci_lower"] < a["prediction"] < a["ci_upper"] for a in p["predictions"]) and "0.8 quantile of y" in p["prediction_is"]
      and p["predictions"][0]["prediction"] != m["predictions"][0]["prediction"], "predict of a quantile model: the quantile and its credible intervals")
err, msg = tool("predict", model_id=qm["model_id"], data=regression[:5], intervals="prediction")
check(err and "fit two models, with quantile 0.05 and 0.95" in msg, "a quantile model has no prediction intervals, and the error says how to get an interval")
err, s = tool("summarize_model", model_id=qm["model_id"])
check(not err and "Model of the 0.8 quantile of y with k = 5" in s["printed_summary"] and s["summary"]["check_loss"] == qm["training_check_loss"] and "rmse" not in s["summary"],
      "summarize_model of a quantile model")
err, a = tool("convergence_diagnostics", model_id=qm["model_id"])
check(not err and a["max_rhat"] > 0, "convergence_diagnostics of a quantile model")
for name, arguments in (("variable_importance", {}), ("variable_selection", {}), ("importance_test", {}), ("error_assumptions", {}), ("check_assumption_homoskedasticity", {}),
                        ("check_assumption_independence", dict(order=list(range(60)))), ("partial_dependence", dict(predictor="x1"))):
    err, msg = tool(name, model_id=qm["model_id"], **arguments)
    check(err and msg == f"Error: {name} does not take quantile models; this one is of the 0.8 quantile", f"{name} refuses a quantile model")
err, ql = tool("fit_model", data=regression, response="y", quantile=0.3, linear_covariates=["x2"], random_intercepts="g", **SMALL)
check(not err and ql["quantile"] == 0.3 and ql["k"] == 5, "a quantile model with a linear part and random intercepts")
with tempfile.TemporaryDirectory() as d:
    path = os.path.join(d, "quantile.bart")
    err, _ = tool("save_model", model_id=q2["model_id"], path=path)
    err2, back = tool("load_model", path=path)
    err3, p1 = tool("predict", model_id=q2["model_id"], data=regression[:5], intervals="credible")
    err4, p2 = tool("predict", model_id=back.get("model_id"), data=regression[:5], intervals="credible")
    check(not any((err, err2, err3, err4)) and back["quantile"] == 0.8 and back["k"] == 2 and "training_check_loss" not in back and p1 == p2, "a quantile model through the engine's file")
err, cv = tool("cross_validate", data=regression, response="y", quantile=0.8, k_folds=3, num_trees=10)
check(not err and cv["quantile"] == 0.8 and cv["check_loss"] > 0 and 0 < cv["share_below"] <= 1 and "PseudoR1" in cv and "rmse" not in cv, "cross_validate with quantile gives the check loss")
two = [{"x1": r["x1"], "label": r["label"]} for r in rows]
for name in ("fit_model", "cross_validate"):
    for what, says, arguments in (("0", "quantile must be a number strictly between 0 and 1", dict(data=regression, response="y", quantile=0)),
                                  ("1", "quantile must be a number strictly between 0 and 1", dict(data=regression, response="y", quantile=1)),
                                  ("two classes", "quantile: only for a regression", dict(data=two, response="label", quantile=0.5)),
                                  ("an ordinal response", "quantile: only for a regression", dict(data=three_kinds, response="kind", ordered_levels=["low", "mid", "high"], quantile=0.5)),
                                  ("response_transform log", "quantile does not take response_transform log", dict(data=skewed, response="pay", response_transform="log", quantile=0.5))):
        err, msg = tool(name, **arguments)
        check(err and says in msg, f"{name} with quantile refuses {what}")
for what, says, arguments in (("three classes", "quantile: only for a regression", dict(data=three_kinds, response="kind")),
                              ("a censored response", "quantile does not take censored_column or upper_column", dict(data=aft_rows, response="log_time", censored_column="cens")),
                              ("heteroskedastic", "quantile does not take heteroskedastic", dict(data=regression, response="y", heteroskedastic=True)),
                              ("tune", "quantile does not take tune", dict(data=regression, response="y", tune=True)),
                              ("tune with a linear part", "quantile does not take tune", dict(data=regression, response="y", tune=True, linear_covariates=["x2"]))):
    err, msg = tool("fit_model", quantile=0.5, **arguments)
    check(err and says in msg, f"fit_model with quantile refuses {what}")
for name, key in (("error_assumptions", "note"), ("check_assumption_homoskedasticity", "note")):
    err, a = tool(name, model_id=fit["model_id"])
    check(not err and "response_transform log" in a[key] and "heteroskedastic true" in a[key], f"{name} says what to try when the check fails")
err, of = tool("fit_model", data=ordinal, response="grade", ordered_levels=["C", "B", "A"], **SMALL)
err2, p = tool("predict", model_id=of["model_id"], data=ordinal[:3])
err3, q = tool("predict", model_id=of["model_id"], data=ordinal[:3], type="class")
check(not err and of["task"] == "ordinal" and of["classes"] == ["C", "B", "A"] and not err2 and list(p["predictions"][0]) == ["C", "B", "A"]
      and not err3 and all(max(r, key=r.get) == c["prediction"] for r, c in zip(p["predictions"], q["predictions"])), "ordinal model")
err, cl = tool("fit_model", data=ordinal, response="grade", ordered_levels=["C", "B", "A"], ordinal_link="cloglog", **SMALL)
check(not err and cl["task"] == "ordinal", "ordinal model with the link cloglog")
err, msg = tool("fit_model", data=ordinal, response="grade", ordered_levels=["C", "B"], **SMALL)
check(err and "A" in msg or not R_SERVER and "three" in msg, "levels that are not listed are an error")
with tempfile.TemporaryDirectory() as d:
    ok = True
    for m, kind in ((af, "regression"), (vf, "regression"), (lf, "regression"), (of, "ordinal")):
        path = os.path.join(d, m["model_id"] + ".bart")
        e1, _ = tool("save_model", model_id=m["model_id"], path=path)
        e2, back = tool("load_model", path=path)
        ok = ok and not e1 and not e2 and back["kind"] == kind and back.get("censored") == m.get("censored")
        new = regression[:3]
        ok = ok and tool("predict", model_id=m["model_id"], data=new) == tool("predict", model_id=back["model_id"], data=new)
    check(ok, "models with additions to the sampler through the engine's file")
LEVELS_3 = ["C", "B", "A"]
graded = [dict(r, w=random.gauss(0, 1), g=random.choice("abc")) for r in ordinal]
mixed = dict(data=graded, response="grade", ordered_levels=LEVELS_3, linear_covariates=["w"], random_intercepts="g")
err, msg = tool("fit_model", ordinal_link="cloglog", **mixed, **SMALL)
check(err and "cloglog" in msg, "the link cloglog with a linear part or random intercepts, which the engine does not have, is a clear error")
err, om = tool("fit_model", **mixed, **SMALL)
check(not err and om["task"] == "ordinal" and sorted(om["predictors"]) == ["g", "w", "x1", "x2"], "ordinal model with a linear part and random intercepts")
for what, m, tested in (("ordinal model", of, ["x1"]), ("cloglog model", cl, ["x1"]), ("ordinal model with a linear part and random intercepts", om, ["x1"])):
    err, t = tool("importance_test", model_id=m["model_id"], predictors=tested, num_permutations=9)
    check(not err and t["pval"] == 0.1 and t["tested"] == tested and "ranked probability score" in t["note"]
          and 0 < t["observed_error_estimate"] < t["permuted_error"]["0%"], f"importance_test, {what}")
    err, imp = tool("variable_importance", model_id=m["model_id"], num_replicates=3)
    check(not err and [i["predictor"] for i in imp["importance"]] == ["x1", "x2"] and abs(sum(i["inclusion_proportion"] for i in imp["importance"]) - 1) < 1e-6
          and all(i["sd"] >= 0 for i in imp["importance"]), f"variable_importance, {what}: the predictors of the trees")
    err, sel = tool("variable_selection", model_id=m["model_id"], num_permutations=20, num_replicates=2)
    check(not err and "x1" in sel["selected_local"] and all(set(sel[k]) <= {"x1", "x2"} for k in ("selected_local", "selected_global_max", "selected_global_se")),
          f"variable_selection, {what}")
    err, pd = tool("partial_dependence", model_id=m["model_id"], predictor="x1")
    level_rows = {c: [r for r in pd["partial_dependence"] if r["level"] == c] for c in LEVELS_3} if not err else {}
    check(not err and [r["level"] for r in pd["partial_dependence"][::11]] == LEVELS_3 and len(pd["latent"]) == 11
          and all(abs(sum(level_rows[c][i]["average_prediction"] for c in LEVELS_3) - 1) < 1e-6 for i in range(11))
          and all(r["lower"] <= r["average_prediction"] <= r["upper"] for r in pd["latent"])
          and all(0 <= r["lower"] <= r["upper"] <= 1 and 0 <= r["average_prediction"] <= 1 for r in pd["partial_dependence"])  # the mean of draws near 0 can be above their band
          and level_rows["A"][-1]["average_prediction"] > level_rows["A"][0]["average_prediction"]
          and pd["latent"][-1]["average_prediction"] > pd["latent"][0]["average_prediction"], f"partial_dependence, {what}: probabilities of the levels, and the latent mean")
for tested in (["w"], ["g"], None):
    err, t = tool("importance_test", model_id=om["model_id"], num_permutations=9, **({"predictors": tested} if tested else {}))
    check(not err and 0 < t["pval"] <= 1 and t["tested"] == (tested or "all predictors (omnibus)"), f"importance_test of an ordinal model: {tested or 'all'}")
err, pd = tool("partial_dependence", model_id=om["model_id"], predictor="w", conf_level=0.8)
check(not err and len(pd["partial_dependence"]) == 33, "partial_dependence of an ordinal model on a predictor of the linear part")
for name in ("g_a", "g", "nope"):
    check(tool("partial_dependence", model_id=om["model_id"], predictor=name)[0], f"partial_dependence of an ordinal model refuses the groups and unknown predictors: {name}")
for name, more, size in (("variable_importance", {}, (800, 600)), ("variable_selection", dict(num_permutations=19, num_replicates=2), (800, 800)),
                         ("importance_test", dict(num_permutations=5), (800, 600)), ("partial_dependence", dict(predictor="x1"), (800, 600))):
    err, c = content_of(name, model_id=om["model_id"], plot=True, **more)
    check(not err and len(c) == 2 and c[1]["mimeType"] == "image/png" and png_size(base64.b64decode(c[1]["data"])) == size, f"{name} of an ordinal model with its plot")
    check(json.loads(c[0]["text"]) == tool(name, model_id=om["model_id"], **more)[1], f"{name} of an ordinal model: the same numbers with the plot")
SHORT = dict(num_burn_in=20, num_samples=50, tune=True, k_folds=2)
for what, arguments in (("an ordinal model", dict(data=ordinal, response="grade", ordered_levels=LEVELS_3)), ("a mixed ordinal model", mixed),
                        ("a cloglog model", dict(data=ordinal, response="grade", ordered_levels=LEVELS_3, ordinal_link="cloglog"))):
    err, tuned = tool("fit_model", num_trees=5, **arguments, **SHORT)
    err2, chosen = tool("fit_model", **arguments, **SHORT)
    err3, t = tool("importance_test", model_id=tuned["model_id"], predictors=["x1"], num_permutations=3) if not err else (True, None)
    check(not err and tuned["task"] == "ordinal" and tuned["num_trees"] == 5 and not err2 and chosen["num_trees"] in (50, 200) and not err3, f"tuning of {what}")
CV_ERRORS = ("misclassification_error", "ranked_probability_score", "brier_score", "log_loss")
for what, arguments in (("probit", dict(data=ordinal)), ("cloglog", dict(data=ordinal, ordinal_link="cloglog")),
                        ("with a linear part and random intercepts", dict(data=graded, linear_covariates=["w"], random_intercepts="g"))):
    err, cv = tool("cross_validate", response="grade", ordered_levels=LEVELS_3, k_folds=2, num_trees=10, **arguments)
    check(not err and all(cv[k] > 0 for k in CV_ERRORS) and cv["ranked_probability_score"] < 0.4 and "rmse" not in cv, f"cross_validate of an ordinal response, {what}")
for says, arguments in (("ordinal", dict(data=regression, response="y", random_intercepts="g")), ("ordinal", dict(data=ordinal, response="grade", ordinal_link="cloglog")),
                        ("three", dict(data=[r for r in ordinal if r["grade"] != "A"], response="grade", ordered_levels=["C", "B"])),
                        ("not listed", dict(data=ordinal, response="grade", ordered_levels=["C", "B", "D"])),
                        ("only for a regression", dict(data=ordinal, response="grade", ordered_levels=LEVELS_3, response_transform="log"))):
    err, msg = tool("cross_validate", k_folds=2, num_trees=10, **arguments)
    check(err and says in msg, f"cross_validate refuses arguments that do not go with the response: {says}")
if not R_SERVER:
    # the servers in Python and JavaScript check the arguments, which R's leaves to the functions of the package
    err, msg = tool("fit_model", data=regression, response="y", trees=10)
    check(err and "trees" in msg and "num_trees" in msg, "an unknown argument is an error that names the ones there are")
    err, msg = tool("fit_model", data=regression, response="y", num_trees="ten")
    check(err and "num_trees" in msg, "an argument of the wrong type is an error")
    err, cv = tool("cross_validate", data=classification, response="label", k_folds=2, num_trees=10)
    check(not err and 0 <= cv["misclassification_error"] < 0.5 and cv["log_loss"] > 0, "cross_validate classification")
    err, msg = tool("variable_importance", model_id=loaded["model_id"])
    check(err and "training data" in msg, "a loaded model has no training data, and the error says so")
    err, p = tool("predict", model_id=fit["model_id"], data=[{"x1": 0.5, "x2": 0.5, "g": "new"}])
    check(not err and "new" in p["warnings"][0], "a value of a text column that the model has not seen gives a warning")
    with tempfile.TemporaryDirectory() as d:  # the same data from a CSV file
        path = os.path.join(d, "data.csv")
        with open(path, "w", encoding="utf-8") as f:
            f.write('"x1","x2","g","y"\n' + "".join(f'{r["x1"]!r},{r["x2"]!r},"{r["g"]}",{r["y"]!r}\n' for r in regression))
        err, same = tool("fit_model", data_csv_path=path, response="y", num_trees=10, num_chains=2, num_burn_in=50, num_samples=200)
        check(not err and same["training_rmse"] == fit["training_rmse"], "a CSV file gives the same model as the rows inline")
    check(call("ping")["result"] == {} and call("nope")["error"]["code"] == -32601, "ping, and an unknown method")
    proc.stdin.write("not json\n"); proc.stdin.flush()
    check(json.loads(proc.stdout.readline())["error"]["code"] == -32700, "a line that is not JSON is a parse error")
err, msg = tool("hazard_ratio", model_id=fit["model_id"], data_1=regression[:1], data_0=regression[:1])
check(err and "survival" in msg, "a tool used on the wrong kind of model says which kinds it takes")
err, cv = tool("cross_validate", data=regression, response="y", k_folds=2, num_trees=10)
check(not err and cv["rmse"] > 0 and "log_density" not in cv, "cross_validate")
err, cv = tool("cross_validate", data=regression, response="y", k_folds=2, num_trees=10, log_density=True)
err2, cv2 = tool("cross_validate", data=regression, response="y", k_folds=2, num_trees=10, log_density=True, heteroskedastic=True)
check(not err and not err2 and cv["log_density"] != cv2["log_density"] and cv2["rmse"] > 0 and "pointwise_log_density" not in cv,
      "cross_validate with heteroskedastic noise, and the log density")
err, msg = tool("cross_validate", data=classification, response="label", k_folds=2, num_trees=10, log_density=True)
err2, msg2 = tool("cross_validate", data=regression, response="y", k_folds=2, num_trees=10, log_density=True, quantile=0.5)
check(err and "only for a regression" in msg and err2 and "quantile does not take log_density" in msg2, "the log density is for a regression that is not of a quantile")
err, msg = tool("predict", model_id="nope", data=regression[:1])
check(err and "unknown model_id" in msg, "an unknown model is a clear tool error")
err, msg = tool("predict", model_id=fit["model_id"], data=[{"x1": 0.5}])
check(err and "x2" in msg, "missing predictor columns are named")
err, msg = tool("fit_model", data=regression, response="nope")
check(err and "nope" in msg, "an unknown response is named")
# what went wrong once in the R server: data inline lost their digits, arrays of one element became scalars, a seed depended on the threads
tiny = [{"x": i * 1e-6, "y": float(i % 20)} for i in range(60)]
for i, r in enumerate(tiny):
    r["x"] = (i % 20) * 1e-6
err, tf = tool("fit_model", data=tiny, response="y", num_trees=20, num_burn_in=50, num_samples=100)
check(not err and tf["training_pseudo_r2"] > 0.9, "inline predictors around 1e-5 keep their digits")
check(tf["predictors"] == ["x"], "an array of one element stays an array")
err, sel = tool("variable_selection", model_id=fit["model_id"], num_permutations=20, num_replicates=2)
check(not err and all(isinstance(sel[k], list) for k in ("selected_local", "selected_global_max", "selected_global_se")), "the selected predictors are arrays")
err, it = tool("importance_test", model_id=fit["model_id"], predictors=["x1"], num_permutations=2)
check(not err and it["tested"] == ["x1"], "the tested predictors are an array")
err, cv = tool("cross_validate", data=[{"x1": r["x1"], "b": int(r["x1"] > 0.5)} for r in rows], response="b", k_folds=2, num_trees=10)
check(not err and "misclassification_error" in cv and "rmse" not in cv, "cross_validate takes a response of 0 and 1 as classes, as fit_model does")
err, cv = tool("cross_validate", data=three, response="kind", k_folds=2, num_trees=10)
check(("fit_model" in cv) if err else ("misclassification_error" in cv and "rmse" not in cv), "cross_validate with three classes: errors of classes, or a refusal")
err, one = tool("fit_model", data=[{"x1": r["x1"], "kind": r["kind"]} for r in three], response="kind", num_trees=10, num_burn_in=50, num_samples=50)
err2, imp = tool("variable_importance", model_id=one["model_id"])
check(not err and not err2 and imp["importance"] == [{"predictor": "x1", "inclusion_proportion": 1}], "variable_importance of a multiclass model with one predictor")
err, it = tool("importance_test", model_id=mfit["model_id"], predictors=["x1"], num_permutations=9)
check(not err and it["pval"] == 0.1 and it["tested"] == ["x1"] and "Brier" in it["note"], "importance_test of a multiclass model, whose error is the Brier score")

if R_SERVER:  # a plot that cannot be written, here for want of the temporary folder, is a tool error; the server goes on, and leaves no files
    main_process = proc
    with tempfile.TemporaryDirectory() as d:
        proc = subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True, encoding="utf-8", cwd=d,
                                env={**os.environ, "TMPDIR": d})
        err, f = tool("fit_model", data=regression, response="y", num_trees=5, num_burn_in=10, num_samples=20)
        ask = dict(model_id=f["model_id"], predictor="x1")
        err2, c = content_of("partial_dependence", plot=True, **ask)
        err3, _ = tool("check_assumption_homoskedasticity", model_id=f["model_id"], tests=["white"])
        left = [name for _, _, files in os.walk(d) for name in files if name.endswith((".png", ".pdf"))]
        check(not err and not err2 and not err3 and len(c) == 2 and left == [], "plots leave no files, in the temporary folder or in the working directory")
        for name in os.listdir(d):
            shutil.rmtree(os.path.join(d, name))
        err, c = content_of("partial_dependence", plot=True, **ask)
        err2, c2 = content_of("partial_dependence", **ask)
        check(err and len(c) == 1 and c[0]["text"].startswith("Error: ") and not err2 and len(c2) == 1, "a plot that fails is a tool error, and the tool still works without it")
        proc.stdin.close(); proc.wait(timeout=30)
    proc = main_process

# the tools that fit models, with a seed (fit_recurrent takes its settings as fit_survival does). variable_selection with its plot, which shows the proportions that its numbers leave out
size = dict(num_trees=10, num_burn_in=50, num_samples=50)
SEEDED = [
    ("fit_model", dict(data=regression, response="y", **size)),
    ("predict", dict(model_id="m1", data=regression[:5])),
    ("variable_importance", dict(model_id="m1", num_replicates=2)),
    ("variable_selection", dict(model_id="m1", num_permutations=5, num_replicates=2, plot=True)),
    ("importance_test", dict(model_id="m1", num_permutations=5)),
    ("cross_validate", dict(data=regression, response="y", k_folds=2, num_trees=10)),
    ("cross_validate", dict(data=classification, response="label", k_folds=2, num_trees=10)),
    ("fit_model", dict(data=regression, response="y", tune=True, k_folds=2, **size)),
    ("fit_causal", dict(data=causal_rows, response="y", treatment="z", **size)),
    ("fit_survival", dict(data=plain, time="time", event="event", num_time_points=5, **size)),
    ("fit_hurdle", dict(data=hurdle_rows, response="spend", **size)),
    ("predict", dict(model_id="m5", data=hurdle_rows[:3])),
    ("linearity_test", dict(data=regression, response="y", num_permutations=5)),
    ("check_assumption_homoskedasticity", dict(model_id="m1", num_permutations=5)),
    ("check_assumption_independence", dict(model_id="m1", order=list(range(60)), groups=[i // 6 for i in range(60)])),
    ("fit_causal", dict(data=causal_rows, response="y", treatment="z", method="bcf", **size)),
    ("fit_model", dict(data=ordinal, response="grade", ordered_levels=["C", "B", "A"], **size)),
    ("fit_model", dict(data=aft_rows, response="log_time", censored_column="cens", heteroskedastic=True, **size)),
    ("fit_model", dict(data=three, response="kind", **size)),
    ("importance_test", dict(model_id="m9", num_permutations=5)),
    ("fit_model", dict(data=skewed, response="pay", response_transform="log", **size)),
    ("importance_test", dict(model_id="m10", num_permutations=5)),
    ("cross_validate", dict(data=skewed, response="pay", response_transform="log", k_folds=2, num_trees=10)),
    # ordinal models; not variable_selection, whose models have one chain per thread for them, as in R
    ("variable_importance", dict(model_id="m7", num_replicates=2)),
    ("importance_test", dict(model_id="m7", num_permutations=5)),
    ("partial_dependence", dict(model_id="m7", predictor="x1")),
    ("fit_model", dict(**mixed, **size)),
    ("variable_importance", dict(model_id="m11", num_replicates=2)),
    ("importance_test", dict(model_id="m11", predictors=["w", "g"], num_permutations=5)),
    ("partial_dependence", dict(model_id="m11", predictor="w")),
    ("cross_validate", dict(k_folds=2, num_trees=10, **mixed)),
    ("fit_model", dict(num_trees=5, **mixed, **SHORT)),
    ("check_calibration", dict(model_id="m1", k_folds=3)),
    ("check_systematic_error_regions", dict(model_id="m1", k_folds=3)),
]

def seeded(threads):
    """The answers of a new server with so many threads"""
    lines = "".join(json.dumps({"jsonrpc": "2.0", "id": i, "method": "tools/call", "params": {"name": n, "arguments": a}}) + "\n" for i, (n, a) in enumerate(SEEDED))
    done = subprocess.run(command, input=lines, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True, encoding="utf-8",
                          env={**os.environ, "BARTMACHINE_MCP_THREADS": str(threads)})
    return [json.loads(line)["result"] for line in done.stdout.splitlines()]
one, three_threads = seeded(1), seeded(3)
wrong = [f"{name}: {r['content'][0]['text']}" for (name, _), r in zip(SEEDED, one) if r["isError"]]
check(len(one) == len(three_threads) == len(SEEDED) and not wrong, "the tools that fit models answer" + "".join(f", but not {w}" for w in wrong))
depends = [name for (name, _), a, b in zip(SEEDED, one, three_threads) if a != b]
check(not depends, "a seed gives the same answer for any BARTMACHINE_MCP_THREADS" + "".join(f", but not {name}" for name in depends))
ms = tool("list_models")[1]
check(len(ms) >= 14 and all("kind" in m for m in ms), "list_models")
# the checks of fitted models
def checked(what, condition, name, **arguments):
    err, answer = tool(name, **arguments)
    check(not err and condition(answer), what + (f": {answer}" if err else ""))
    return answer
def says(what, words, name, **arguments):
    err, msg = tool(name, **arguments)
    check(err and words in msg, f"{what} is an error that says so" + ("" if err and words in msg else f", not {msg}"))
held_out = dict(data=regression, response="y")
probabilities = lambda table: all(0 <= t["p_value"] <= 1 for t in table)
c = checked("check_calibration of a regression", lambda c: [t["test"] for t in c["tests"]] == ["location", "spread", "skewness", "omnibus", "coverage"] and probabilities(c["tests"])
            and [list(v) for v in c["coverage_by_prediction"]] == [["from", "to", "n", "coverage", "lower", "upper"]] * 4
            and [v["level"] for v in c["coverage"]] == [0.5, 0.8, 0.9, 0.95] and len(c["pit_histogram"]) == 10, "check_calibration", model_id=fit["model_id"], k_folds=3)
new = checked("check_calibration with data", lambda n: n["tests"] != c["tests"], "check_calibration", model_id=fit["model_id"], **held_out)
checked("a loaded model is checked with data", lambda n: n == new, "check_calibration", model_id=loaded["model_id"], **held_out)
says("a loaded model without data", "needs the training data", "check_calibration", model_id=loaded["model_id"])
says("data without the response", "response", "check_calibration", model_id=fit["model_id"], data=regression)
says("a response without data", "only with data", "check_calibration", model_id=fit["model_id"], response="y")
says("an exposure of a regression", "count models", "check_calibration", model_id=fit["model_id"], **{**held_out, "exposure_column": "x1"})
says("a quantile model", "quantile", "check_calibration", model_id=qm["model_id"])
checked("check_calibration of a classification", lambda c: {t["level"] for t in c["tests"]} == {"no"} and list(c["calibration_error"]) == ["no"] and c["bins"][0]["n"] > 0,
        "check_calibration", model_id=cfit["model_id"])
checked("check_calibration of a classification with data", lambda c: len(c["tests"]) == 2, "check_calibration", model_id=cfit["model_id"], data=classification, response="label")
says("an unknown label", "new_y has levels the model was not trained on: maybe", "check_calibration", model_id=cfit["model_id"], data=[{**r, "label": "maybe"} for r in classification],
     response="label")
checked("check_calibration of a multiclass model", lambda c: set(c["calibration_error"]) == {"low", "mid", "high"} and len(c["tests"]) == 6, "check_calibration", model_id=mfit["model_id"], k_folds=3)
checked("check_calibration of a censored regression", lambda c: probabilities(c["tests"]), "check_calibration", model_id=af["model_id"], data=aft_rows, response="log_time", censored_column="cens")
one_model = checked("log_predictive_density", lambda d: d["n"] == 60 and abs(d["mean"] * 60 - d["log_density"]) < 1e-5, "log_predictive_density", model_id=fit["model_id"])
pair = checked("log_predictive_density of two models", lambda d: d["log_density"] == one_model["log_density"] and d["difference_se"] > 0
               and abs(d["log_density"] - d["compared_with"][0]["log_density"] - d["difference"]) < 1e-5, "log_predictive_density", model_id=fit["model_id"],
               compare_with=tool("fit_model", data=regression, response="y", heteroskedastic=True, **SMALL)[1]["model_id"])
paired = tool("fit_model", data=regression, response="y", heteroskedastic=True, **SMALL)[1]["model_id"]
two = checked("log_predictive_density of two models with data", lambda d: d["n"] == 20 and abs(d["log_density"] - d["compared_with"][0]["log_density"] - d["difference"]) < 1e-5,
              "log_predictive_density", model_id=fit["model_id"], compare_with=paired, data=regression[:20], response="y")
# the same from the densities of single rows: the difference and its standard error are those of pairs
single = [tool("log_predictive_density", model_id=fit["model_id"], compare_with=paired, data=[r], response="y")[1] for r in regression[:20]]
by_row = [d["difference"] for d in single]
middle = sum(by_row) / 20
check(abs(sum(by_row) - two["difference"]) < 1e-4 and abs((20 / 19 * sum((v - middle) ** 2 for v in by_row)) ** 0.5 - two["difference_se"]) < 1e-4
      and single[0].get("difference_se") is None, "difference and difference_se are of the pairs of log densities")
for what, rows in (("fewer", regression[1:]), ("other", regression[::-1])):
    other = tool("fit_model", data=rows, response="y", **SMALL)[1]["model_id"]
    says(f"a second model of {what} rows", "both must be of the same rows and response", "log_predictive_density", model_id=fit["model_id"], compare_with=other)
of_log = tool("fit_model", data=[{**r, "y": r["y"] + 100} for r in regression], response="y", **SMALL)[1]["model_id"]
checked("a model of y and one of log(y) are compared", lambda d: d["difference_se"] > 0, "log_predictive_density", model_id=of_log,
        compare_with=tool("fit_model", data=[{**r, "y": r["y"] + 100} for r in regression], response="y", response_transform="log", **SMALL)[1]["model_id"])
says("an unknown second model", "unknown model_id", "log_predictive_density", model_id=fit["model_id"], compare_with="m999")
checked("check_posterior_predictive of counts", lambda c: c["statistics"][0]["statistic"] == "share_zeros" and probabilities(c["statistics"]), "check_posterior_predictive", model_id=ct["model_id"])
says("an unknown statistic", "share_zeros", "check_posterior_predictive", model_id=fit["model_id"], statistics=["median"])
says("check_posterior_predictive of a classification", "check_calibration", "check_posterior_predictive", model_id=cfit["model_id"])
s = checked("check_survival_predictions", lambda s: s["summary"][0]["measure"] == "concordance" and len(s["risk_groups"]) == 4 and s["brier"], "check_survival_predictions",
            model_id=sv["model_id"], k_folds=3)
checked("check_survival_predictions with data", lambda s: len(s["risk_groups"]) == 3 and len(s["brier"]) == 2, "check_survival_predictions", model_id=sv["model_id"], data=plain, time="time",
        event="event", num_groups=2, times=[2, 4])
says("survival data without the event", "time and event", "check_survival_predictions", model_id=sv["model_id"], data=plain, time="time")
says("check_survival_predictions of a regression", "bart_machine_survival", "check_survival_predictions", model_id=fit["model_id"])
for what, id in (("an S-learner", cz["model_id"]), ("a Bayesian causal forest", bz["model_id"])):
    checked(f"check_causal_assumptions of {what}", lambda c: [o["arm"] for o in c["overlap"]] == ["treated", "control"] and len(c["sensitivity"]) == 3 and c["balance"] and c["benchmarks"],
            "check_causal_assumptions", model_id=id, estimand="ATT", k_folds=3)
says("check_causal_assumptions of a regression", "causal", "check_causal_assumptions", model_id=fit["model_id"])
for name, id, size in (("check_survival_predictions", sv["model_id"], (800, 350 + 230 * 3)), ("check_causal_assumptions", cz["model_id"], (800, 1050))):
    err, both = content_of(name, model_id=id, k_folds=3, plot=True)
    image = b"" if err else base64.b64decode(both[1]["data"])
    check(not err and png_size(image) == size and len(image) < 300_000, f"{name}: its plots in one picture")
    if os.environ.get("MCP_TEST_IMAGES"):
        with open(os.path.join(os.environ["MCP_TEST_IMAGES"], f"{'r' if R_SERVER else os.path.basename(command[0])}-{name}.png"), "wb") as f:
            f.write(image)
r = checked("check_systematic_error_regions", lambda r: r["regions"] and probabilities(r["regions"]) and sum(g["n"] for g in r["regions"]) == 60, "check_systematic_error_regions",
            model_id=fit["model_id"], k_folds=3)
checked("check_systematic_error_regions in a column that the model does not have", lambda r: all("site" in g["region"] for g in r["regions"]), "check_systematic_error_regions",
        model_id=fit["model_id"], data=[{**q, "site": i, "y": q["y"] + 3 * (i > 30)} for i, q in enumerate(regression)], response="y", search_in=["site"])
says("a column to search in that is not there", "search_in", "check_systematic_error_regions", model_id=fit["model_id"], search_in=["site"])
checked("check_extrapolation", lambda e: e["n"] == 5 and e["num_outside"] >= 1 and e["rows"][0]["row"] == 1 and "x1" in e["rows"][0]["outside"] and 1 <= e["rows"][0]["nearest_training_row"] <= 60,
        "check_extrapolation", model_id=fit["model_id"], data=[{**regression[0], "x1": 9}, *regression[1:5]])
says("check_extrapolation of a loaded model", "needs the training data", "check_extrapolation", model_id=loaded["model_id"], data=regression[:5])
proc.stdin.close()
check(proc.wait(timeout=30) == 0, "the server ends when its input does")
print("RESULT mcp-test ok", " ".join(command))
