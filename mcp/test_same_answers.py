#!/usr/bin/env python3
"""The bartMachine MCP servers against each other: the same calls give the same numbers, and a model file that one server writes loads in the others and
predicts the same. mcp/test_servers.sh runs it.

  python3 mcp/test_same_answers.py COMMAND COMMAND...     each a server's command line in one argument, the reference (R's) first

Compared are the parts of an answer that both servers give, to 1e-6 (the answers have 8 digits)."""
import json, math, os, random, shlex, subprocess, sys, tempfile


class Server:
    def __init__(self, command, threads=None):
        self.command, self.count = command, 0
        env = {**os.environ, "BARTMACHINE_MCP_THREADS": str(threads)} if threads else None
        self.process = subprocess.Popen(shlex.split(command), stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True, encoding="utf-8", env=env)

    def request(self, method, params):
        self.count += 1
        self.process.stdin.write(json.dumps({"jsonrpc": "2.0", "id": self.count, "method": method, "params": params}) + "\n")
        self.process.stdin.flush()
        return json.loads(self.process.stdout.readline())["result"]

    def tool(self, name, **arguments):
        result = self.request("tools/call", {"name": name, "arguments": arguments})
        text = result["content"][0]["text"]
        if result["isError"]:
            sys.exit(f"FAIL: {name} in {self.command}: {text}")
        return json.loads(text)


# what differs by design: texts, times, and what R's server gives in another form or to more digits
SKIP = {"model_id", "note", "prediction_is", "printed_summary", "time_to_build", "num_cores", "confusion_matrix", "written_to", "saved", "warnings",
        "residual_sd_by_fitted",  # R puts tied fitted values, which can differ in the last bit, into different bins
        "version", "fitted_decile", "normality_p_val", "zero_mean_p_val", "num_chains"}
# R rounds the misclassification errors of its models to 3 decimals
ROUNDED = ("misclassification", "observed_error_estimate", "permuted_error")
compared = 0


def differences(a, b, where="", rounded=ROUNDED):
    global compared
    if isinstance(a, dict) and isinstance(b, dict):
        return [d for key in a.keys() & b.keys() - SKIP for d in differences(a[key], b[key], f"{where}.{key}", rounded)]
    if isinstance(a, list) and isinstance(b, list):
        return [f"{where}: lengths {len(a)} and {len(b)}"] if len(a) != len(b) else [d for i, (x, y) in enumerate(zip(a, b)) for d in differences(x, y, f"{where}[{i}]", rounded)]
    compared += 1
    if isinstance(a, (int, float)) and isinstance(b, (int, float)):
        tolerance = 6e-4 if any(name in where for name in rounded) and max(abs(a), abs(b)) <= 1 else 1e-6 * max(1, abs(a))
        return [] if abs(a - b) <= tolerance else [f"{where}: {a} and {b}"]
    return [] if a == b else [f"{where}: {a!r} and {b!r}"]


random.seed(3)
rows = []
for _ in range(60):
    r = {"x1": random.random(), "x2": random.random() * 1e-3, "g": random.choice("abc"), "f": random.random() < 0.5}
    r |= {"y": 2 * r["x1"] + random.gauss(0, 0.2), "z": int(random.random() < 0.3 + 400 * r["x2"]), "b": int(r["x1"] + random.gauss(0, 0.2) > 0.5)}
    r |= {"label": "yes" if r["x1"] + random.gauss(0, 0.2) > 0.4 else "no", "kind": ("low", "mid", "top")[min(2, int(3 * r["x1"]))]}
    r |= {"spend": 0 if random.random() > r["x1"] else 1 + 1000 * r["x2"], "time": 1 + int(8 * random.random() ** (1 + r["x1"])), "event": int(random.random() < 0.7)}
    r["cause"] = random.choice([0, 1, 2])
    rows.append(r)
more = random.Random(4)  # of its own, so that the data above stay as they were
for r in rows:
    log_time, end = 1 + r["x1"] + more.gauss(0, 0.3), more.uniform(0.8, 2.6)
    r |= {"log_time": min(log_time, end), "cens": log_time > end, "upper": r["y"] + (more.random() if more.random() < 0.3 else 0), "w": more.gauss(0, 1)}
more = random.Random(5)
for r in rows:
    r["pay"] = 1000 * math.exp(2 * r["x1"] + more.gauss(0, 0.4))
more = random.Random(6)
for r in rows:
    r["hours"] = round(more.uniform(0.5, 4), 2)
    r["calls"] = sum(more.random() < 0.02 for _ in range(int(50 * r["hours"] * (0.5 + 2 * r["x1"]))))
X = ("x1", "x2", "g", "f")
history = [[t for t in range(1, r["time"] + 1) if t % 3 == 1] for r in rows]


def data(*names, n=None):
    return [{name: r[name] for name in X + names} for r in rows[:n]]


SIZE = {"num_trees": 10, "num_burn_in": 50, "num_samples": 100}
FITS = {
    "regression": ("fit_model", dict(data=data("y"), response="y", num_chains=2)),
    "regression, other options": ("fit_model", dict(data=data("y"), response="y", seed=7, k=3, q=0.75, nu=10, alpha=0.9, beta=1.5, sparse=False)),
    "classification of 0 and 1": ("fit_model", dict(data=data("b"), response="b", num_chains=1)),
    "classification of texts": ("fit_model", dict(data=data("label"), response="label", num_chains=2)),
    "multiclass": ("fit_model", dict(data=data("kind"), response="kind", num_chains=1)),
    "multiclass, sequential": ("fit_model", dict(data=data("kind"), response="kind", num_chains=1, multiclass_method="sequential", class_order=["mid", "low", "top"])),
    "multiclass, logit": ("fit_model", dict(data=data("kind"), response="kind", num_chains=2, multiclass_method="logit")),
    "causal": ("fit_causal", dict(data=data("z", "y"), response="y", treatment="z", num_chains=1)),
    "causal, sparse covariates": ("fit_causal", dict(data=data("z", "y"), response="y", treatment="z", num_chains=1, sparse_covariates_only=True)),
    "causal, binary": ("fit_causal", dict(data=data("z", "label"), response="label", treatment="z", num_chains=1, propensity=False, conf_level=0.9)),
    "survival": ("fit_survival", dict(data=data("time", "event"), time="time", event="event", num_chains=1)),
    "competing risks": ("fit_survival", dict(data=data("time", "cause"), time="time", event="cause", num_chains=1, num_time_points=5)),
    "recurrent": ("fit_recurrent", dict(data=data("time"), end_time="time", event_times=history, num_chains=1)),
    "hurdle": ("fit_hurdle", dict(data=data("spend"), response="spend", num_chains=1)),
    "count": ("fit_count", dict(data=data("calls"), response="calls", num_chains=1)),
    "count, negative binomial": ("fit_count", dict(data=data("calls", "hours"), response="calls", exposure_column="hours", family="negative_binomial", prior_sd=0.7,
                                                   dispersion_prior=[4, 2], conf_level=0.9, num_chains=2)),
    "bcf": ("fit_causal", dict(data=data("z", "y"), response="y", treatment="z", method="bcf", num_chains=1, exclude_flagged=True, conf_level=0.9)),
    "censored": ("fit_model", dict(data=data("log_time", "cens"), response="log_time", censored_column="cens", num_chains=2)),
    "censored, intervals": ("fit_model", dict(data=data("y", "upper"), response="y", upper_column="upper", num_chains=1)),
    "heteroskedastic": ("fit_model", dict(data=data("y"), response="y", heteroskedastic=True, num_chains=2)),
    "nonparametric errors": ("fit_model", dict(data=data("y"), response="y", nonparametric_errors=True, num_chains=2)),
    "nonparametric errors, linear part": ("fit_model", dict(data=data("y", "w"), response="y", nonparametric_errors=True, error_prior={"nu": 5, "q": 0.9, "mean_scale": 5},
                                                              linear_covariates=["w"], num_chains=1)),
    "ordinal": ("fit_model", dict(data=data("kind"), response="kind", ordered_levels=["low", "mid", "top"], num_chains=2)),
    "ordinal, cloglog": ("fit_model", dict(data=data("kind"), response="kind", ordered_levels=["top", "mid", "low"], ordinal_link="cloglog", num_chains=1)),
    "ordinal, linear part and random intercepts": ("fit_model", dict(data=data("kind", "w"), response="kind", ordered_levels=["low", "mid", "top"], linear_covariates=["w"],
                                                                     random_intercepts="g", num_chains=2)),
    "linear part": ("fit_model", dict(data=data("y", "w"), response="y", linear_covariates=["w"], num_chains=2)),
    "random intercepts": ("fit_model", dict(data=data("y"), response="y", random_intercepts="g", num_chains=2)),
    "linear part and random intercepts": ("fit_model", dict(data=data("label", "w"), response="label", linear_covariates=["w"], random_intercepts="g", num_chains=2)),
    "log": ("fit_model", dict(data=data("pay"), response="pay", response_transform="log", num_chains=2)),
    "log, heteroskedastic": ("fit_model", dict(data=data("pay"), response="pay", response_transform="log", heteroskedastic=True, num_chains=2)),
    "log, linear part and random intercepts": ("fit_model", dict(data=data("pay", "w"), response="pay", response_transform="log", linear_covariates=["w"], random_intercepts="g", num_chains=2)),
    "quantile": ("fit_model", dict(data=data("y"), response="y", quantile=0.8, num_chains=2)),
    "quantile, k of 2": ("fit_model", dict(data=data("y"), response="y", quantile=0.8, k=2, num_chains=1)),
    "quantile, linear part and random intercepts": ("fit_model", dict(data=data("y", "w"), response="y", quantile=0.3, linear_covariates=["w"], random_intercepts="g", num_chains=2)),
}
WITH_PARTS = ("quantile, linear part and random intercepts", "nonparametric errors, linear part", "linear part", "random intercepts", "linear part and random intercepts", "log, linear part and random intercepts",
              "ordinal, linear part and random intercepts")
OF_ORDINAL = [("variable_importance", dict(num_replicates=3)), ("importance_test", dict(num_permutations=9)), ("importance_test", dict(predictors=["x1", "g"], num_permutations=9)),
              ("partial_dependence", dict(predictor="x1", conf_level=0.9)), ("partial_dependence", dict(predictor="f_TRUE")), ("summarize_model", {})]
OF_MIXED_ORDINAL = [*OF_ORDINAL, ("importance_test", dict(predictors=["w"], num_permutations=9)), ("importance_test", dict(predictors=["g"], num_permutations=9)),
                    ("partial_dependence", dict(predictor="w"))]


def predictions(server, kind, id):
    new = dict(model_id=id, data=data("time", "w", "hours", n=8))
    if kind.startswith(("regression", "censored", "heteroskedastic", "nonparametric errors", "linear part", "random intercepts", "log")) and kind != "linear part and random intercepts":
        if kind.startswith("censored"):
            return [server.tool("predict", intervals="credible", **new), server.tool("predict", intervals="prediction", conf_level=0.8, **new),
                    server.tool("predict", times=[1, 2, 4, 8], **new), server.tool("predict", times=[0.5, 1, 2], log_scale=False, rmst_horizon=1.5, conf_level=0.8, **new)]
        return [server.tool("predict", intervals="credible", **new), server.tool("predict", intervals="prediction", conf_level=0.8, **new),
                server.tool("predict", summarize_posterior_via="median", **new), server.tool("predict", summarize_posterior_via="mode", **new)]
    if kind.startswith(("classification", "multiclass", "ordinal", "linear part and")):
        return [server.tool("predict", **new), server.tool("predict", type="class", **new)]
    if kind.startswith("quantile"):  # no prediction intervals
        return [server.tool("predict", intervals="credible", conf_level=0.9, **new), server.tool("predict", summarize_posterior_via="median", **new)]
    if kind == "recurrent":
        return [server.tool("predict", end_time="time", event_times=history[:8], **new)]
    out = [server.tool("predict", **new)]
    if kind.startswith("count"):
        out.append(server.tool("predict", exposure_column="hours", conf_level=0.8, **new))
    if kind in ("survival", "competing risks"):
        out += [server.tool("predict", rmst_horizon=3, **new), server.tool("hazard_ratio", model_id=id, data_1=data(n=5), data_0=data()[5:9])]
    return out


# the checks of fitted models. The errors of a model's probabilities have all their digits
def held_out(*names, response, **more):
    return dict(data=data(*names)[::-1][:40], response=response, **more)


CALIBRATION, DENSITY, REGIONS = "check_calibration", "log_predictive_density", "check_systematic_error_regions"
FAR = [{**r, "x1": 3 * r["x1"], "w": 0.0} for r in data()[:20]]
CHECKS = {
    "regression": [(CALIBRATION, {}), (CALIBRATION, dict(k_folds=3, seed=5, conf_level=0.8)), (CALIBRATION, held_out("y", response="y")), (DENSITY, {}), (DENSITY, held_out("y", response="y")),
                   ("check_posterior_predictive", {}), ("check_posterior_predictive", dict(statistics=["mean", "max"], seed=4, conf_level=0.8)), (REGIONS, {}),
                   (REGIONS, dict(max_depth=1, search_in=["x2", "g"], k_folds=3)), (REGIONS, held_out("y", "w", response="y", search_in=["w"])), ("check_extrapolation", dict(data=FAR))],
    "classification of 0 and 1": [(CALIBRATION, {}), (CALIBRATION, held_out("b", response="b")), (DENSITY, {}), (REGIONS, {})],
    "classification of texts": [(CALIBRATION, held_out("label", response="label")), (REGIONS, held_out("label", response="label")), ("check_extrapolation", dict(data=FAR))],
    "multiclass": [(CALIBRATION, dict(k_folds=3)), (CALIBRATION, held_out("kind", response="kind")), (DENSITY, dict(k_folds=3)), ("check_extrapolation", dict(data=FAR))],
    "causal": [("check_causal_assumptions", {}), ("check_causal_assumptions", dict(estimand="ATT", k_folds=3, seed=2, conf_level=0.8))],
    "causal, binary": [("check_causal_assumptions", {})], "bcf": [("check_causal_assumptions", dict(k_folds=3))],
    "survival": [("check_survival_predictions", dict(k_folds=3)), ("check_survival_predictions", dict(data=data("time", "event")[:40], time="time", event="event", num_groups=2, times=[2, 4]))],
    "hurdle": [(CALIBRATION, dict(k_folds=3)), (DENSITY, held_out("spend", response="spend")), ("check_posterior_predictive", {}), (REGIONS, {})],
    "count": [(CALIBRATION, dict(k_folds=3)), (DENSITY, {}), ("check_posterior_predictive", {}), (REGIONS, dict(k_folds=3))],
    "count, negative binomial": [(CALIBRATION, held_out("calls", "hours", response="calls", exposure_column="hours")), (DENSITY, {}), ("check_posterior_predictive", {})],
    "censored": [(CALIBRATION, dict(k_folds=3)), (CALIBRATION, held_out("log_time", "cens", response="log_time", censored_column="cens")), (DENSITY, dict(k_folds=3)),
                 ("check_survival_predictions", dict(k_folds=3))],
    "censored, intervals": [(CALIBRATION, held_out("y", "upper", response="y", upper_column="upper"))],
    "heteroskedastic": [(CALIBRATION, dict(k_folds=3)), (DENSITY, dict(k_folds=3)), (REGIONS, dict(k_folds=3))],
    "nonparametric errors": [(CALIBRATION, dict(k_folds=3)), ("check_posterior_predictive", {})],
    "ordinal": [(CALIBRATION, dict(k_folds=3)), (CALIBRATION, held_out("kind", response="kind"))],
    "linear part and random intercepts": [(CALIBRATION, dict(k_folds=3)), (CALIBRATION, held_out("label", "w", response="label"))],
}
servers = [Server(command) for command in sys.argv[1:]]
if len(servers) < 2:
    sys.exit(__doc__)
failed = []


def compare(what, answers):
    if what.startswith("log"):  # what an answer about a model of log(y) says of its scale is compared too, also that every server says it
        said = [json.dumps([[d.get("scale"), d.get("response_transform"), d.get("prediction_is")] for d in (a if isinstance(a, list) else [a])]) for a in answers]
        of_y = "cross_validate" in what  # its errors are those of predictions of y
        if len(set(said)) > 1 or ("the errors of predictions of y" if of_y else "log(y)") not in said[0]:
            print("FAIL:", what, *said)
            failed.append(what)
    for server, answer in zip(servers[1:], answers[1:]):
        found = differences(answers[0], answer, rounded=ROUNDED[:1] if "ordinal" in what else ROUNDED)  # the ranked probability score has all its digits
        print("ok:" if not found else "FAIL:", f"{what}: {servers[0].command.split()[0]} and {server.command.split()[0]}", *found[:4])
        failed.extend(found)


# no server has a tool or an argument that the reference does not know
tools = [{t["name"]: set(t["inputSchema"]["properties"]) for t in server.request("tools/list", {})["tools"]} for server in servers]
for server, have in zip(servers[1:], tools[1:]):
    extra = [name for name in have if not have[name] <= tools[0].get(name, set())]
    print("FAIL:" if extra else "ok:", f"the tools and arguments of {server.command.split()[0]} are among those of the reference", *extra)
    failed.extend(extra)

with tempfile.TemporaryDirectory() as folder:
    for kind, (tool, arguments) in FITS.items():
        fits = [server.tool(tool, **{**SIZE, **arguments}) for server in servers]
        if kind in WITH_PARTS:  # R lists the columns of the linear part and of the groups last, the packages in the order of the data
            fits = [{**fit, "predictors": sorted(fit["predictors"])} for fit in fits]
        compare(f"{kind}: the fit", fits)
        expected = [predictions(server, kind, fit["model_id"]) for server, fit in zip(servers, fits)]
        compare(f"{kind}: predictions", expected)
        for i, (writer, fit) in enumerate(zip(servers, fits)):
            path = os.path.join(folder, f"{i} {kind}.bart")
            writer.tool("save_model", model_id=fit["model_id"], path=path)
            for reader in servers:
                if reader is not writer:
                    read = predictions(reader, kind, reader.tool("load_model", path=path)["model_id"])
                    if kind == "bcf":  # a loaded one is of another kind, with other names
                        read = [[[q["cate"], q["lower"], q["upper"]] for q in p["predictions"]] for p in read]
                        found = differences([[[q["estimate"], q["lower"], q["upper"]] for q in p["predictions"]] for p in expected[0]], read)
                    else:
                        found = differences(expected[0], read)
                    print("ok:" if not found else "FAIL:", f"{kind}: written by {writer.command.split()[0]}, read by {reader.command.split()[0]}", *found[:4])
                    failed.extend(found)
        of_regression = [("importance_test", dict(predictors=["x1", "g"], num_permutations=9)), ("variable_importance", dict(num_replicates=3)),
                           ("variable_selection", dict(num_permutations=20, num_replicates=2)), ("partial_dependence", dict(predictor="x1", conf_level=0.9)),
                           ("partial_dependence", dict(predictor="f_TRUE")), ("error_assumptions", {}), ("convergence_diagnostics", {}), ("summarize_model", {}),
                           ("check_assumption_homoskedasticity", dict(num_permutations=19)), ("check_assumption_homoskedasticity", dict(tests=["bart", "white"], num_permutations=9, seed=4)),
                           ("check_assumption_independence", dict(order=[r["w"] for r in rows], groups=[i // 6 for i in range(60)], coordinates=["x1", "x2"])),
                           ("check_assumption_independence", dict(order="x2", groups="g", coordinates=[[r["x1"], r["w"]] for r in rows], max_lag=3, k_neighbors=4, seed=9))]
        refits = {
            "regression": of_regression, "log": of_regression, "log, heteroskedastic": [("error_assumptions", {}), ("convergence_diagnostics", {}), ("summarize_model", {})],
            "censored": [("error_assumptions", {}), ("convergence_diagnostics", {}), ("summarize_model", {})],
            **{part: [("convergence_diagnostics", {}), ("summarize_model", {})] for part in WITH_PARTS},
            "ordinal": [("convergence_diagnostics", {}), *OF_ORDINAL], "ordinal, cloglog": OF_ORDINAL,
            "ordinal, linear part and random intercepts": [("convergence_diagnostics", {}), *OF_MIXED_ORDINAL],
            "log, linear part and random intercepts": [("error_assumptions", {}), ("convergence_diagnostics", {}), ("summarize_model", {})],
            "heteroskedastic": [("error_assumptions", {}), ("convergence_diagnostics", {}), ("summarize_model", {})],
            "nonparametric errors": [("error_density", {}), ("error_density", dict(grid=[-1, 0, 1], conf_level=0.8)), ("convergence_diagnostics", {}), ("summarize_model", {})],
            "nonparametric errors, linear part": [("error_density", {}), ("summarize_model", {})],
            "multiclass": [("variable_importance", {}), ("importance_test", dict(num_permutations=9)), ("importance_test", dict(predictors=["x1", "g"], num_permutations=9)), ("summarize_model", {})],
            "multiclass, sequential": [("variable_importance", {}), ("importance_test", dict(predictors=["x1"], num_permutations=9)), ("summarize_model", {})],
            "multiclass, logit": [("variable_importance", {}), ("importance_test", dict(predictors=["x1"], num_permutations=9)), ("summarize_model", {})],
            "classification of texts": [("importance_test", dict(num_permutations=9)), ("partial_dependence", dict(predictor="x2")), ("convergence_diagnostics", {}),
                                        ("summarize_model", {})],
        }.get(kind, [("summarize_model", {})])
        refits = [*refits, *CHECKS.get(kind, [])]
        for name, more in refits:
            answers = [server.tool(name, model_id=fit["model_id"], **more) for server, fit in zip(servers, fits)]
            if kind in WITH_PARTS:  # the order of the predictors, as above
                answers = [{**d, "predictors": sorted(d["predictors"])} if "predictors" in d else d for d in answers]
            compare(f"{kind}: {name}", answers)
compare("cross_validate regression", [server.tool("cross_validate", data=data("y"), response="y", num_trees=10) for server in servers])
for name in ("label", "b"):
    compare(f"cross_validate {name}", [server.tool("cross_validate", data=data(name), response=name, num_trees=10) for server in servers])
compare("cross_validate, heteroskedastic", [server.tool("cross_validate", data=data("y"), response="y", num_trees=10, heteroskedastic=True, log_density=True) for server in servers])
compare("cross_validate, variance_prior_sd", [server.tool("cross_validate", data=data("y"), response="y", num_trees=10, heteroskedastic=True, variance_prior_sd=0.5, log_density=True) for server in servers])
compare("heteroskedastic: fit_model with tune", [server.tool("fit_model", data=data("y"), response="y", heteroskedastic=True, variance_prior_sd=0.5, tune=True, k_folds=3, num_burn_in=50, num_samples=100)
                                                 for server in servers])
compare("log, cross_validate, log density", [server.tool("cross_validate", data=data("pay"), response="pay", num_trees=10, response_transform="log", log_density=True) for server in servers])
compare("log, cross_validate", [server.tool("cross_validate", data=data("pay"), response="pay", num_trees=10, response_transform="log") for server in servers])
answers = [server.tool("cross_validate", data=data("pay"), response="pay", num_trees=10, response_transform="log", heteroskedastic=True, variance_prior_sd=10) for server in servers]
compare("log, cross_validate, unreliable means", answers)
same = len(answers[0]["warnings"]) == 1 and all(a["warnings"] == answers[0]["warnings"] for a in answers)
failed.extend([] if same else ["unreliable means"])
print("ok:" if same else "FAIL:", "cross_validate says the same of unreliable means", *([] if same else [a.get("warnings") for a in answers]))
compare("cross_validate, median", [server.tool("cross_validate", data=data("y"), response="y", num_trees=10, summarize_posterior_via="median") for server in servers])
compare("log, cross_validate, heteroskedastic, mode", [server.tool("cross_validate", data=data("pay"), response="pay", num_trees=10, response_transform="log", heteroskedastic=True,
                                                                   summarize_posterior_via="mode") for server in servers])
for name, more in (("quantile, cross_validate", {}), ("quantile, cross_validate, median", dict(k_folds=3))):
    compare(name, [server.tool("cross_validate", data=data("y"), response="y", num_trees=10, quantile=0.5 if more else 0.8, **more) for server in servers])
compare("log, fit_model with tune", [server.tool("fit_model", data=data("pay"), response="pay", response_transform="log", tune=True, k_folds=3, num_burn_in=50, num_samples=100)
                                     for server in servers])
compare("multiclass, logit: fit_model with tune", [server.tool("fit_model", data=data("kind"), response="kind", multiclass_method="logit", tune=True, k_folds=3, num_burn_in=50, num_samples=100)
                                                   for server in servers])
compare("fit_model with tune", [server.tool("fit_model", data=data("y"), response="y", tune=True, k_folds=3, num_chains=1, num_burn_in=50, num_samples=100) for server in servers])
ORDINAL = {kind: {name: value for name, value in arguments.items() if name != "num_chains"} for kind, (_, arguments) in FITS.items() if kind.startswith("ordinal")}
for kind, arguments in ORDINAL.items():
    compare(f"{kind}: cross_validate", [server.tool("cross_validate", num_trees=10, k_folds=3, **arguments) for server in servers])
    answers = [server.tool("fit_model", tune=True, k_folds=3, num_burn_in=50, num_samples=100, **arguments) for server in servers]
    compare(f"{kind}: fit_model with tune", [{**d, "predictors": sorted(d["predictors"])} for d in answers])
    compare(f"{kind}: importance_test of the tuned model", [server.tool("importance_test", model_id=d["model_id"], predictors=["x1"], num_permutations=3) for server, d in zip(servers, answers)])
# variable_selection of an ordinal model fits models with one chain per thread: the same numbers for the same number of threads. JavaScript's has one
for threads in (1, 3):
    alike = [server for server in servers if threads == 1 or not server.command.startswith("node")]
    if len(alike) < 2:
        continue
    selecting = [Server(server.command, threads) for server in alike]
    for kind in ORDINAL:
        ids = [server.tool("fit_model", **{**SIZE, **FITS[kind][1]})["model_id"] for server in selecting]
        chosen = [server.tool("variable_selection", model_id=id, num_permutations=20, num_replicates=2) for server, id in zip(selecting, ids)]
        for server, answer in zip(selecting[1:], chosen[1:]):
            found = differences(chosen[0], answer)
            print("ok:" if not found else "FAIL:", f"{kind}: variable_selection, threads: {threads}", *found[:4])
            failed.extend(found)
    for server in selecting:
        server.process.stdin.close()
        server.process.wait(timeout=30)
if "allow_rds" not in tools[0]["load_model"]:  # R's server refuses three or more classes
    for name in ("kind",):
        answers = [server.tool("cross_validate", data=data(name), response=name, num_trees=10) for server in servers]
        for answer in answers[1:]:
            found = differences(answers[0], answer)
            print("ok:" if not found else "FAIL:", f"cross_validate {name}", *found[:4])
            failed.extend(found)
for what, arguments in {
    "linear": dict(data=data("y"), response="y"),
    "of two predictors, another seed": dict(data=data("y"), response="y", predictors=["x1", "g"], seed=5),
    "not linear": dict(data=[{"x1": r["x1"], "x2": r["x2"], "y": (r["x1"] - 0.5) ** 2} for r in rows], response="y"),
}.items():
    compare(f"linearity_test: {what}", [server.tool("linearity_test", num_permutations=19, **arguments) for server in servers])
for server in servers:
    server.process.stdin.close()
    server.process.wait(timeout=30)
print(f"RESULT mcp-same-answers {'fail' if failed else 'ok'} {compared} values compared, {len(failed)} differ")
sys.exit(bool(failed))
