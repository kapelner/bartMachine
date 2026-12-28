"""Does pymc_bart, as installed, give its chains different random numbers? Two classes, so that the trees are all that is random:

    python calibration/python_bakeoff/check_seeds.py

prints, for fits with two values of random_seed and for the same with fit.py's correction, how far apart the draws of the chains and of the fits are."""
import logging

import numpy as np
import pymc as pm
import pymc_bart as pmb

from fit import seed_the_chains


def draws(seed):
    rng = np.random.default_rng(1)
    X = rng.random((150, 3))
    y = (rng.random(150) < X[:, 0]).astype(int)
    with pm.Model():
        mu = pmb.BART("mu", X, y, m=20)
        pm.Bernoulli("y", p=pm.math.invprobit(mu), observed=y)
        return pm.sample(draws=50, tune=50, chains=4, cores=4, random_seed=seed, progressbar=False, mp_ctx="fork",
                         compute_convergence_checks=False).posterior["mu"].transpose("chain", "draw", ...).values


if __name__ == "__main__":
    logging.getLogger("pymc").setLevel(logging.ERROR)
    for label in ("as installed", "with a seed per chain"):
        if label != "as installed":
            seed_the_chains()
        a, again, b = draws(1), draws(1), draws(2)
        print(f"{label}: largest difference between chains {np.abs(a - a[:1]).max():.3g}, between fits with random_seed 1 and 1 "
              f"{np.abs(a - again).max():.3g}, with 1 and 2 {np.abs(a - b).max():.3g}")
