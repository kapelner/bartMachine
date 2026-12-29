"""One fit of one package, in a process of its own (started by study.py): python fit.py PACKAGE INPUT.npz OUTPUT.npz

INPUT has X, y, X_test, seed, cores, classification, the study's settings and `probe`; OUTPUT has
  f       draws x test rows: f(X_test), for two classes on the probit scale
  sigma   the draws of the error's sd that go with them (regression)
  chain   the chain of each draw
  secs, cpu            wall and CPU seconds (all threads and child processes) of the fit plus those draws. The import of the package is not in
                       them, but whatever it compiles for the data is, as a user who fits a model once waits for it
  secs_warm, cpu_warm  with probe: the same fit again in the same process, with everything compiled
  mem     with probe = 2: the peak memory of the process and its children above that before the fit, in MB (such a fit is not timed)

The packages (PACKAGES in study.py) and what is matched. Every package gets the same 200 trees, 4 chains, 250 burn-in and 250 kept iterations a chain,
tree prior 0.95 (1 + d)^-2, and the same estimate of sigma for its prior with nu = 3, q = 0.9, unless noted:
  bartmachinematched  bartmachine with sparse=False, sample_k=False: the model of the other packages
  bartmachine         bartmachine at its defaults (two classes: 1500 draws)
  bartz               bartz.BART.mc_gbart, with bartMachine's centre (the midrange of y; 0 for two classes), leaf sd, and no minimum size of a leaf
                      (mc_gbart's is 5). Left as they are: the largest depth, 5, and the grid of 100 cuts
  pymcbart            pymc_bart in a PyMC model with a normal (or probit Bernoulli) likelihood and the same prior of sigma^2. All trees are updated in
                      every iteration, batch=(1, 1), as the other packages do. No argument sets its leaf sd (sd(y) / sqrt(m), or 3 / sqrt(m) for two
                      classes, for the first two trees; from then on, through the burn-in, the running sd of the trees' predictions), its centre,
                      mean(y), or its largest depth
  pymcbartdefault     pymc_bart as its users get it: 50 trees, a tenth of them updated in an iteration, 1000 tuning and 1000 kept iterations a chain,
                      sigma ~ HalfNormal(sd(y))
Both runs of pymc_bart have a correction, seed_the_chains(): 0.14.0 with bartrs 0.4.0 starts the tree sampler of every chain from seed 0 (check_seeds.py).
"""
import os
import resource
import sys
import threading
import time

import numpy as np


def sigma_estimate(X, y):
    """bartMachine's: the residual sum of squares of least squares over n - 1, or the variance of y when p >= n (competitors.R, sigsq_hat)."""
    n = len(y)
    if X.shape[1] >= n:
        return float(np.std(y, ddof=1))
    A = np.column_stack([np.ones(n), X])
    e = y - A @ np.linalg.lstsq(A, y, rcond=None)[0]
    return float(np.sqrt(e @ e / (n - 1)))


def make_bartmachine(d, matched):
    import bartmachine
    from scipy.stats import norm

    def fit():
        options = dict(num_trees=d["trees"], num_burn_in=d["burn_in"], num_chains=d["chains"], seed=d["seed"], num_threads=d["cores"])
        if matched:
            options.update(num_samples=d["draws"], sparse=False, sample_k=False)
        m = bartmachine.bart_machine(d["X"], d["y"].astype(int) if d["classification"] else d["y"], classification=d["classification"], **options)
        f = m.bart_machine_get_posterior(d["X_test"], num_threads=d["cores"]).T
        if d["classification"]:
            assert m.classes[1] == 1
            return norm.ppf(np.clip(f, 1e-15, 1 - 1e-15)), None
        return f, np.sqrt(m.get_sigsqs())
    return fit


def make_bartz(d):
    from bartz.BART import mc_gbart

    def fit():
        y, X = d["y"], d["X"]
        if d["classification"]:
            own = dict(type="pbart", y_train=y.astype(bool), offset=0.0)
        else:
            own = dict(type="wbart", y_train=y, offset=(y.min() + y.max()) / 2, sigest=sigma_estimate(X, y))
        m = mc_gbart(x_train=X, x_test=d["X_test"], ntree=d["trees"], nskip=d["burn_in"], ndpost=d["draws"], keepevery=1, mc_cores=d["chains"],
                     seed=d["seed"], printevery=None,
                     bart_kwargs=dict(init_kw=dict(min_points_per_leaf=1, min_points_per_decision_node=2)), **own)
        f = np.asarray(m.yhat_test, dtype=float)  # waits for the computation; chain after chain
        return f, None if d["classification"] else np.asarray(m.sigma_, dtype=float)
    return fit


def seed_the_chains():
    """Gives the tree sampler of each chain a seed of its own, from the generator that PyMC has for the chain. pymc_bart does not: PGBART never sets the
    seed of its PyBartSettings, whose default is 0, so all chains draw the same trees (for two classes the chains are then copies of one another).

    Returns a list to which every chain adds its last fitted values when it stores its forests. pymc_bart stores the forests in the order in which the
    chains end, without the number of the chain; the lock makes the order of this list the same. (Predicting the training rows does not tell the chains
    apart: in training, pymc_bart adds a little noise to columns with repeated whole numbers.)

    PGBART is changed in this process, so the chains must be forked from it (mp_ctx="fork")."""
    import multiprocessing

    from bartrs import PGBART
    from bartrs.bartrs import PyBartSettings, PySampler
    setup_chain, astep, lock = PGBART.setup_chain, PGBART.astep, multiprocessing.get_context("fork").Lock()
    ends = multiprocessing.get_context("fork").Manager().list()

    def seeded_setup_chain(self, rng, tune, draws):
        settings = PyBartSettings(**self._settings_params, seed=int(rng.integers(2**63)))
        self.pg_bart = PySampler.init(x=np.asfortranarray(self.X), y=self.bart.Y, model=self.compiled_pymc_model.get_function_pointer(), settings=settings)
        setup_chain(self, rng, tune, draws)

    def recording_astep(self, q):
        if self.tune or self._non_tune_steps + 1 != self.n_draws:
            return astep(self, q)
        with lock:  # the last draw, after which astep() stores the forests
            result = astep(self, q)
            assert self._synced_all_trees
            ends.append(np.array(result[0]).reshape(-1))
        return result
    PGBART.setup_chain, PGBART.astep = seeded_setup_chain, recording_astep
    return ends


def make_pymcbart(d, default):
    import logging

    import pymc as pm
    import pymc_bart as pmb
    from bartrs import PGBART
    from pymc_bart.utils import _get_posterior_sampler
    from scipy.stats import chi2
    logging.getLogger("pymc").setLevel(logging.ERROR)
    ends = seed_the_chains()
    trees, tune, per_chain = (50, 1000, 1000) if default else (d["trees"], d["burn_in"], d["draws"] // d["chains"])

    def fit():
        y, X = d["y"], d["X"]
        ends[:] = []
        with pm.Model():
            mu = pmb.BART("mu", X, y, m=trees)
            if d["classification"]:
                pm.Bernoulli("y", p=pm.math.invprobit(mu), observed=y.astype(int))
            else:
                if default:
                    sigma = pm.HalfNormal("sigma", y.std())
                else:  # nu lambda / chi2_nu, with lambda such that P(sigma < the estimate) = 0.9
                    scale = sigma_estimate(X, y) ** 2 * chi2.ppf(0.1, 3)
                    sigma = pm.Deterministic("sigma", pm.math.sqrt(pm.InverseGamma("sigsq", 1.5, scale / 2)))
                pm.Normal("y", mu, sigma, observed=y)
            step = None if default else PGBART([mu], batch=(1.0, 1.0))
            fitted = pm.sample(draws=per_chain, tune=tune, chains=d["chains"], cores=min(d["chains"], d["cores"]), random_seed=d["seed"], step=step,
                               mp_ctx="fork", progressbar=False, compute_convergence_checks=False)
        sampler = _get_posterior_sampler(mu.owner.op)
        in_sample = fitted.posterior["mu"].transpose("chain", "draw", ...).values
        n_draws = sampler.n_draws
        assert n_draws == per_chain * d["chains"], n_draws
        # the chain of each stored forest: the one whose last fitted values are those recorded with it
        gap = np.abs(np.stack(list(ends))[:, None, :] - in_sample[None, :, -1, :]).max(axis=2)
        chain_of = gap.argmin(axis=1)
        if sorted(chain_of) != list(range(d["chains"])) or gap.min(axis=1).max() > 1e-6 * max(1.0, np.abs(in_sample).max()):
            raise RuntimeError(f"the stored forests do not match the chains: {gap}")
        f = sampler.sample_posterior(np.ascontiguousarray(d["X_test"], dtype=float), list(range(n_draws)), None)[:, 0, :]
        f = f.reshape(d["chains"], per_chain, -1)[np.argsort(chain_of)].reshape(n_draws, -1)
        sigma = None if d["classification"] else fitted.posterior["sigma"].transpose("chain", "draw").values.reshape(-1)
        return f, sigma
    return fit


def cpu_seconds():
    own, children = (resource.getrusage(w) for w in (resource.RUSAGE_SELF, resource.RUSAGE_CHILDREN))
    return own.ru_utime + own.ru_stime + children.ru_utime + children.ru_stime


def tree_memory():
    """The memory of this process and all below it in MB, shared pages counted once (PSS)."""
    total, todo = 0, [os.getpid()]
    while todo:
        pid = todo.pop()
        try:
            for task in os.listdir(f"/proc/{pid}/task"):
                with open(f"/proc/{pid}/task/{task}/children") as c:
                    todo += [int(x) for x in c.read().split()]
            with open(f"/proc/{pid}/smaps_rollup") as s:
                total += next(int(line.split()[1]) for line in s if line.startswith("Pss:"))
        except (OSError, StopIteration):
            pass
    return total / 1024


def main():
    package, source, target = sys.argv[1:]
    with np.load(source) as z:
        d = {k: z[k] if z[k].ndim else z[k].item() for k in z.files}
    fit = {"bartmachinematched": lambda: make_bartmachine(d, True), "bartmachine": lambda: make_bartmachine(d, False), "bartz": lambda: make_bartz(d),
           "pymcbart": lambda: make_pymcbart(d, False), "pymcbartdefault": lambda: make_pymcbart(d, True)}[package]()
    out = {}
    if d["probe"] == 2:
        before, peak, done = tree_memory(), [0.0], threading.Event()

        def watch():
            while not done.is_set():
                peak[0] = max(peak[0], tree_memory())
                time.sleep(0.005)
        watcher = threading.Thread(target=watch)
        watcher.start()
        try:
            fit()
        finally:
            done.set()
            watcher.join()
        out["mem"] = peak[0] - before
    else:
        for suffix in ("", "_warm")[:1 + d["probe"]]:
            t, c = time.perf_counter(), cpu_seconds()
            f, sigma = fit()
            out["secs" + suffix], out["cpu" + suffix] = time.perf_counter() - t, cpu_seconds() - c
            if not suffix:
                out.update(f=f, chain=np.repeat(np.arange(d["chains"]), len(f) // d["chains"]), **({} if sigma is None else {"sigma": sigma}))
    np.savez(target, **out)


if __name__ == "__main__":
    main()
