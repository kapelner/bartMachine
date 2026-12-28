"""The Python packages for BART compared with bartmachine, bartMachine's Python package, in Python. A shard of the calibration study:

    python calibration/python_bakeoff/study.py --component py-sim-friedman --out rows.csv [--reps 10] [--cores 4] [--packages bartz,...]

Writes rows (component, setting, n, rep, metric, value) as calibration/run_study.R does; metrics are <metric>_<package>. Every fit runs in a process of
its own (fit.py, which says what is matched between the packages). The simulations have the functions, sizes and settings of run_study.R, but their data are
drawn by NumPy, so a replicate here is not the replicate of that number there. A fit that fails or takes too long gives error_<package>.

Components: py-sim-<name> (all of SIMULATIONS), py-sim-<name>-regression / -classification (half of one), py-bench-small, py-bench-large,
py-bench-highdim, py-bench-letters (the repository's data sets, on the folds that calibration/competitors.R uses: 5, 3, 10, 5), py-speed (time by n)."""
import argparse
import os
import pathlib
import subprocess
import sys
import tempfile
import time

import numpy as np
import pandas as pd
from arviz_stats.base import array_stats
from scipy.optimize import brentq
from scipy.special import expit
from scipy.stats import norm

HERE = pathlib.Path(__file__).resolve().parent
PACKAGES = ["bartmachinematched", "bartmachine", "bartz", "pymcbart", "pymcbartdefault"]
SETTINGS = dict(trees=200, burn_in=250, draws=1000, chains=4)  # draws: of all chains together
TIMEOUT = float(os.environ.get("BART_STUDY_COMPETITOR_TIMEOUT", "1200"))  # seconds, one fit


def friedman(X):
    return 10 * np.sin(np.pi * X[:, 0] * X[:, 1]) + 20 * (X[:, 2] - 0.5) ** 2 + 10 * X[:, 3] + 5 * X[:, 4]


def correlated(rng, n, p):
    Z = rng.standard_normal((n, p))
    for j in range(1, p):
        Z[:, j] = 0.8 * Z[:, j - 1] + 0.6 * Z[:, j]
    return norm.cdf(Z)


# as dgps in calibration/run_study.R
SIMULATIONS = {
    "friedman": dict(f=friedman, sd=1.0),
    "linear": dict(f=lambda X: 3 * X[:, 0] - 2 * X[:, 1] + X[:, 2] + 0.5 * X[:, 3], sd=0.5),
    "step": dict(f=lambda X: 4.0 * (X[:, 0] > 0.5) + 3.0 * (X[:, 1] > 0.3) * (X[:, 2] < 0.7) - 2.0 * (X[:, 3] > 0.8), sd=1.0),
    "sparse": dict(f=lambda X: 5 * X[:, 0] * X[:, 1] + 3 * np.cos(2 * np.pi * X[:, 2]), sd=0.5),
    "correlated": dict(f=friedman, sd=1.0, X=correlated),
    "highdim": dict(f=friedman, sd=1.0, p=300),
    "hetero": dict(f=friedman, sd=lambda X: 0.2 + 2 * X[:, 0], misspecified=True),
    "heavytail": dict(f=friedman, sd=1.0, noise=lambda rng, n: rng.standard_t(3, n) / np.sqrt(3), misspecified=True),
}
REGRESSIONS = {"py-bench-small": (["r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary", "r_triazine", "r_ankara"], 5),
               "py-bench-large": (["r_compactiv", "r_pole"], 3), "py-bench-highdim": (["r_friedman_hd", "r_treemodel_high_p"], 10)}


class Study:
    def __init__(self, component, cores, packages):
        self.component, self.cores, self.packages, self.rows = component, cores, packages, []

    def record(self, setting, n, rep, metrics):
        self.rows += [(self.component, setting, n, rep, k, float(v)) for k, v in metrics.items()]

    def fit(self, package, X, y, X_test, seed, classification, probe=0):
        """fit.py in a new process: its results, or None (the reason is printed)."""
        with tempfile.TemporaryDirectory() as folder:
            source, target = os.path.join(folder, "in.npz"), os.path.join(folder, "out.npz")
            np.savez(source, X=np.asarray(X, float), y=np.asarray(y, float), X_test=np.asarray(X_test, float), seed=seed, cores=self.cores,
                     classification=classification, probe=probe, **SETTINGS)
            process = subprocess.Popen([sys.executable, str(HERE / "fit.py"), package, source, target], stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                       text=True, start_new_session=True)
            try:
                output, _ = process.communicate(timeout=TIMEOUT)
            except subprocess.TimeoutExpired:
                os.killpg(process.pid, 9)  # with the processes of pymc's chains
                output = process.communicate()[0] + f"\ntook longer than {TIMEOUT:.0f} s"
            if process.returncode or not os.path.exists(target):
                print(f"{package} failed on {self.component}, n = {len(y)}, seed {seed}:\n{output[-3000:]}", flush=True)
                return None
            with np.load(target) as z:
                return {k: z[k] if z[k].ndim else z[k].item() for k in z.files}

    def compare(self, setting, n, rep, X, y, X_test, y_test, seed, truth=None, classification=False, probe=False, packages=None):
        """Every package on one data set. truth: f(X_test), or P(y = 1 | X_test) for two classes, of a simulation. The order of the packages turns
        with the replicate, so that none always runs first."""
        packages = packages or self.packages
        turn = rep % len(packages)
        for package in packages[turn:] + packages[:turn]:
            r = self.fit(package, X, y, X_test, seed, classification, int(probe))
            if r is None:
                self.record(setting, n, rep, {f"error_{package}": 1})
                continue
            m = {k: r[k] for k in ("secs", "cpu", "secs_warm", "cpu_warm") if k in r}
            f, chain = r["f"], r["chain"]
            if classification:
                p = norm.cdf(f).mean(axis=0)
                clipped = np.clip(p, 1e-6, 1 - 1e-6)
                m["brier"] = np.mean((p - y_test) ** 2)
                m["log_loss"] = -np.mean(np.where(y_test == 1, np.log(clipped), np.log(1 - clipped)))
                if truth is not None:
                    low, high = norm.cdf(np.quantile(f, [0.025, 0.975], axis=0))
                    m.update(mae_p=np.mean(np.abs(p - truth)), cov_ci_p=np.mean((truth >= low) & (truth <= high)), width_ci_p=np.mean(high - low))
            else:
                target = y_test if truth is None else truth
                m["rmse" if truth is None else "rmse_f"] = np.sqrt(np.mean((f.mean(axis=0) - target) ** 2))
                low, high = np.quantile(f, [0.025, 0.975], axis=0)
                m["width_ci"] = np.mean(high - low)
                if truth is not None:
                    m["cov_ci_f"] = np.mean((truth >= low) & (truth <= high))
                noise = np.random.default_rng(seed).standard_normal(f.shape)
                low, high = np.quantile(f + r["sigma"][:, None] * noise, [0.025, 0.975], axis=0)
                m.update(cov_pi_y=np.mean((y_test >= low) & (y_test <= high)), width_pi=np.mean(high - low))
                m["rhat_sigsq"] = rhat(by_chain(r["sigma"] ** 2, chain))
            at = np.unique(np.round(np.linspace(0, f.shape[1] - 1, 20)).astype(int))  # as conv_test_rows() in competitors.R
            m["rhat_f"] = np.median([rhat(by_chain(f[:, i], chain)) for i in at])
            m["ess_f"] = np.median([ess(by_chain(f[:, i], chain)) for i in at])
            m["ess_per_cpu_sec"] = m["ess_f"] / m["cpu"]
            if probe:
                memory = self.fit(package, X, y, X_test, seed, classification, 2)
                if memory:
                    m["mem"] = memory["mem"]
            self.record(setting, n, rep, {f"{k}_{package}": v for k, v in m.items()})


def by_chain(v, chain):
    return np.stack([v[chain == c] for c in np.unique(chain)])


def rhat(chains):  # rank-normalised split R-hat and bulk ESS (Vehtari et al. 2021)
    return float(array_stats.rhat(chains, chain_axis=0, draw_axis=1, method="rank"))


def ess(chains):
    return float(array_stats.ess(chains, chain_axis=0, draw_axis=1, method="bulk"))


def simulate(study, name, reps, part):
    s = SIMULATIONS[name]
    p, draw_X, noise = s.get("p", 10), s.get("X", lambda rng, n, p: rng.random((n, p))), s.get("noise", lambda rng, n: rng.standard_normal(n))
    sd = s["sd"] if callable(s["sd"]) else lambda X: s["sd"]
    for n in (250, 1000):
        for rep in range(1, reps + 1):
            seed = 100000 * (1 + list(SIMULATIONS).index(name)) + 1000 * (n == 1000) + rep
            rng = np.random.default_rng(seed)
            X, X_test = draw_X(rng, n, p), draw_X(rng, 500, p)
            f, f_test = s["f"](X), s["f"](X_test)
            y, y_test = f + sd(X) * noise(rng, n), f_test + sd(X_test) * noise(rng, 500)
            if part != "classification":
                study.compare("regression-misspecified" if s.get("misspecified") else "regression", n, rep, X, y, X_test, y_test, seed, truth=f_test,
                              probe=rep == 1)
            if part == "regression":
                continue
            z, z_test = 2 * (f - f.mean()) / f.std(ddof=1), 2 * (f_test - f.mean()) / f.std(ddof=1)
            shift = brentq(lambda b: expit(z + b).mean() - 0.07, -30, 5)
            for setting, b in (("classification", 0.0), ("classification-imbalanced", shift)):
                draw = np.random.default_rng([seed, int(b != 0)])
                yc, truth = draw.random(n) < expit(z + b), expit(z_test + b)
                if yc.all() or not yc.any():
                    continue
                study.compare(setting, n, rep, X, yc, X_test, (draw.random(500) < truth).astype(int), seed, truth=truth, classification=True, probe=rep == 1)


def folds_of(study, name, X, y, folds, classification):
    fold = np.random.default_rng(700000).permutation(np.arange(len(y)) % 10)
    for k in range(folds):
        train = fold != k
        varies = np.ptp(X[train], axis=0) > 0
        study.compare(name, len(y), k + 1, X[train][:, varies], y[train], X[~train][:, varies], y[~train], 700001 + k, classification=classification)


def bench(study, component, data):
    if component == "py-bench-letters":
        d = pd.read_csv(data / "c_letterrecognition.csv", header=None)
        d = d.iloc[np.random.default_rng(930000).permutation(len(d))[:2000]]
        for letter in (0, 4, 12, 25):  # A, E, M, Z
            folds_of(study, f"c_letter_{chr(65 + letter)}_vs_rest", d.iloc[:, :-1].to_numpy(float), (d.iloc[:, -1] == letter).to_numpy(int), 5, True)
        return
    names, folds = REGRESSIONS[component]
    for name in names:
        d = pd.read_csv(data / f"{name}.csv").dropna()
        X = pd.get_dummies(d.iloc[:, :-1], drop_first=True).to_numpy(float)  # as numeric_design(): factors as indicators, the first level left out
        folds_of(study, name, X, d.iloc[:, -1].to_numpy(float), folds, False)
    if component == "py-bench-small":
        for name in ("c_breastcancer", "c_ionosphere"):
            d = pd.read_csv(data / f"{name}.csv", header=None).dropna()
            folds_of(study, name, d.iloc[:, :-1].to_numpy(float), (d.iloc[:, -1] == d.iloc[:, -1].max()).to_numpy(int), folds, True)


def speed(study, reps):
    """Friedman's function with 10 predictors, by n; pymc_bart only where a fit ends in time."""
    for n in (1000, 10000, 100000):
        for rep in range(1, min(reps, 3) + 1):
            rng = np.random.default_rng(990000 + rep)
            X, X_test = rng.random((n, 10)), rng.random((500, 10))
            y, y_test = friedman(X) + rng.standard_normal(n), friedman(X_test) + rng.standard_normal(500)
            packages = [p for p in study.packages if n <= 10000 or not p.startswith("pymcbart")]
            study.compare("speed", n, rep, X, y, X_test, y_test, 990000 + rep, truth=friedman(X_test), probe=rep == 1, packages=packages)


def main():
    a = argparse.ArgumentParser()
    a.add_argument("--component", required=True)
    a.add_argument("--out", required=True)
    a.add_argument("--reps", type=int, default=10)
    a.add_argument("--cores", type=int, default=4)
    a.add_argument("--packages", default=",".join(PACKAGES))
    a.add_argument("--datasets", type=pathlib.Path, default=HERE.parent.parent / "datasets")
    a = a.parse_args()
    packages = a.packages.split(",")
    if not set(packages) <= set(PACKAGES):
        a.error(f"the packages are {', '.join(PACKAGES)}")
    start, component, part = time.time(), a.component, ""
    for half in ("regression", "classification"):
        if component.endswith("-" + half):
            component, part = component.removesuffix("-" + half), half
    study = Study(component, a.cores, packages)
    if component == "py-speed":
        speed(study, a.reps)
    elif component.removeprefix("py-sim-") in SIMULATIONS and component.startswith("py-sim-"):
        simulate(study, component.removeprefix("py-sim-"), a.reps, part)
    elif component in REGRESSIONS or component == "py-bench-letters":
        bench(study, component, a.datasets)
    else:
        a.error(f"there is no component {a.component}")
    pathlib.Path(a.out).parent.mkdir(parents=True, exist_ok=True)
    pd.DataFrame(study.rows, columns=["component", "setting", "n", "rep", "metric", "value"]).to_csv(a.out, index=False)
    print(f"{a.component}: {len(study.rows)} rows in {(time.time() - start) / 60:.1f} min -> {a.out}")


if __name__ == "__main__":
    main()
