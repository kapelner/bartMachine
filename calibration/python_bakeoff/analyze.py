"""The report of the comparison in Python: python analyze.py --in FOLDER --report REPORT-python.md. FOLDER holds the CSV files of study.py's shards.

Ratios are bartmachine's error divided by the package's on the same data, with bartmachine fitted as the model of the other packages
(bartmachinematched). Of a simulated setting or data set it is the ratio of the mean errors over its replicates or folds; replicates on which either fit
failed are left out. Exits with 1 if a fit of bartmachine failed."""
import argparse
import datetime
import os
import pathlib
import sys

import numpy as np
import pandas as pd

LABELS = {"bartmachinematched": "bartmachine", "bartmachine": "bartmachine, its defaults", "bartz": "bartz", "pymcbart": "pymc-bart, matched budget",
          "pymcbartdefault": "pymc-bart, its defaults"}
CELL = ["component", "setting", "n"]
REFERENCE = "bartmachinematched"


def table(rows, header):
    out = ["| " + " | ".join(header) + " |", "|" + "---|" * len(header)]
    return out + ["| " + " | ".join(str(c) for c in r) + " |" for r in rows] + [""]


def number(x, digits=3):
    return "" if x is None or not np.isfinite(x) else f"{x:.{digits}f}"


def wide(d, metric):
    """replicates x packages of one metric"""
    names = {f"{metric}_{p}": p for p in LABELS}
    s = d[d.metric.isin(names)]
    return s.assign(package=s.metric.map(names)).pivot_table(index=[*CELL, "rep"], columns="package", values="value")


def ratios(d, metric, package):
    w = wide(d, metric)
    if not {REFERENCE, package} <= set(w.columns):
        return pd.Series(dtype=float)
    means = w[[REFERENCE, package]].dropna().groupby(level=CELL).mean()
    return means[REFERENCE] / means[package]


def accuracy(d, metric, title):
    rows = []
    for p in LABELS:
        r = ratios(d, metric, p)
        if p != REFERENCE and len(r):
            rows.append([LABELS[p], len(r), number(r.median()), number(r.min()), number(r.max()), f"{(r < 1).sum()} of {len(r)}"])
    return [f"### {title}", "", *table(rows, ["bartmachine divided by", "sets", "median", "smallest", "largest", "below 1"])] if rows else []


def medians(d, metrics, title):
    """per package the median over the fits"""
    packages = [p for p in LABELS if (d.metric == f"secs_{p}").any()]
    rows = [[text, *(number(d.value[d.metric == f"{m}_{p}"].median(), digits) for p in packages)] for m, text, digits in metrics
            if any((d.metric == f"{m}_{p}").any() for p in packages)]
    return [f"### {title}", "", *table(rows, ["median over fits", *(LABELS[p] for p in packages)])] if rows else []


def main():
    a = argparse.ArgumentParser()
    a.add_argument("--in", dest="folder", type=pathlib.Path, required=True)
    a.add_argument("--report", type=pathlib.Path, required=True)
    a = a.parse_args()
    files = sorted(a.folder.rglob("*.csv"))
    if not files:
        sys.exit(f"no CSV files in {a.folder}")
    d = pd.concat([pd.read_csv(f) for f in files], ignore_index=True)
    versions = a.folder.rglob("versions.txt")
    sims, bench = d[d.component.str.startswith("py-sim-")], d[d.component.str.startswith("py-bench-")]
    well = sims[sims.setting == "regression"]
    two = sims[sims.setting.str.startswith("classification")]
    efficiency = [("secs", "seconds a fit, compiling included", 2), ("cpu", "CPU seconds, compiling included", 2), ("secs_warm", "seconds, compiled before", 2),
                  ("cpu_warm", "CPU seconds, compiled before", 2), ("mem", "peak memory (MB)", 0), ("ess_f", "effective draws of f(x)", 0),
                  ("ess_per_cpu_sec", "effective draws per CPU second", 2)]
    spread = [("rhat_sigsq", "R-hat of sigma^2", 3), ("rhat_f", "R-hat of f(x)", 3)]
    out = ["# BART in Python: bartmachine, bartz and pymc-bart", "",
           f"Commit `{os.environ.get('GITHUB_SHA', 'local')}`, {datetime.datetime.now(datetime.timezone.utc):%Y-%m-%d %H:%M} UTC. Every fit was made in Python, "
           "in a process of its own; `calibration/python_bakeoff/fit.py` says what is matched. `bartmachine` is bartMachine's Python package with "
           "the model of the others (`sparse=False, sample_k=False`): 200 trees, 4 chains of 250 burn-in iterations and 250 kept draws. `bartz` has the same model and "
           "settings, except that its trees have a depth of at most 5. `pymc-bart` samples with particle Gibbs and has priors that no argument "
           "changes: \"matched budget\" has the same trees, chains and iterations, all trees updated in each; \"its defaults\" are 50 trees, a tenth updated "
           "in each of 1000 + 1000 iterations of 4 chains. In both, each chain's tree sampler was given a seed of its own, which pymc-bart 0.14.0 does not do "
           "(`check_seeds.py`). Reported only: nothing here is a gate.", ""]
    for v in versions:
        out += ["```", v.read_text().strip(), "```", ""]
        break
    failed = d[d.metric.str.startswith("error_")].groupby(["metric", *CELL]).size().reset_index(name="fits")
    fits = {p: int((d.metric == f"secs_{p}").sum()) for p in LABELS}
    out += ["## Fits", "", *table([[LABELS[p], fits[p], int((d.metric == f"error_{p}").sum())] for p in LABELS], ["package", "fits", "failed"])]
    if len(failed):
        out += table([[r.metric.removeprefix("error_"), r.component, r.setting, r.n, r.fits] for r in failed.itertuples()],
                     ["failed", "component", "setting", "n", "fits"])
    out += ["## Regression", "", *accuracy(sims, "rmse_f", "Simulations: ratio of the RMSE against the true f"),
            *accuracy(bench, "rmse", "Real data: ratio of the RMSE out of sample"),
            *medians(well, [("cov_ci_f", "coverage of f, 95% credible interval", 3), ("cov_pi_y", "coverage of y, 95% prediction interval", 3),
                            ("width_ci", "width of the credible interval", 3), ("width_pi", "width of the prediction interval", 3), *spread],
                     "Well-specified simulations: intervals and convergence"),
            *medians(bench, [("cov_pi_y", "coverage of y, 95% prediction interval", 3), ("rhat_sigsq", "R-hat of sigma^2", 3)], "Real data"),
            *medians(well[well.n == 1000], efficiency, "Well-specified simulations, n = 1000: time and memory")]
    out += ["## Classification with two classes", "", *accuracy(two, "brier", "Simulations: ratio of the Brier score"),
            *accuracy(two, "mae_p", "Simulations: ratio of the mean absolute error of P(y = 1 | x)"),
            *accuracy(bench, "brier", "Real data: ratio of the Brier score"),
            *medians(two, [("cov_ci_p", "coverage of P(y = 1 | x), 95% credible interval", 3), ("rhat_f", "R-hat of the latent f(x)", 3)], "Simulations: intervals"),
            *medians(two[two.n == 1000], efficiency, "Simulations, n = 1000: time and memory")]
    big = d[d.component == "py-speed"]
    if len(big):
        out += ["## Time by the number of rows", "", "Friedman's function with 10 predictors, 3 data sets.", ""]
        for n in sorted(big.n.unique()):
            out += medians(big[big.n == n], [("rmse_f", "RMSE against the true f", 3), *efficiency], f"n = {n}")
    out += ["## Every setting and data set", ""]
    for title, sub, metric in (("RMSE against the true f", sims, "rmse_f"), ("RMSE out of sample", bench, "rmse"), ("Brier score, simulations", two, "brier"),
                               ("Brier score, real data", bench, "brier"), ("Coverage of f", sims, "cov_ci_f"), ("Coverage of y", sims, "cov_pi_y")):
        w = wide(sub, metric)
        if len(w):
            means = w.groupby(level=CELL).mean()
            out += [f"### {title}", "", *table([[*i, *(number(v, 4) for v in r)] for i, r in zip(means.index, means.reindex(columns=list(LABELS)).to_numpy())],
                                               [*CELL, *LABELS.values()])]
    a.report.write_text("\n".join(out) + "\n")
    summary = os.environ.get("GITHUB_STEP_SUMMARY")
    if summary:
        with open(summary, "a") as f:
            f.write("\n".join(out) + "\n")
    for p in LABELS:
        if n := int((d.metric == f"error_{p}").sum()):
            print(f"::warning title=Python comparison::{n} fits of {LABELS[p]} failed")
    ours = [m for m in ("error_bartmachine", "error_bartmachinematched") if (d.metric == m).any()]
    if ours:
        print("::error title=Python comparison::fits of bartmachine failed")
        sys.exit(1)


if __name__ == "__main__":
    main()
