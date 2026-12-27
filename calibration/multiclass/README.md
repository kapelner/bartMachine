# Multiclass classification (2.3.0)

The checks and the comparison behind `multiclass_method` (`?bartMachine_multiclass`, engine `bartMachine/src/bart_multiclass.h`).

## Files

- `exact_check_multiclass.R`: does the multinomial probit sampler draw from the exact posterior? A sibling of
  `calibration/stationarity/exact_check.R`: one tree per utility on 6 records with two distinct predictor values, so every tree is a
  stump or the one split. The exact side (no engine code) integrates the leaf values, the utilities and, for the full covariance,
  Sigma over their prior by Monte Carlo (10 batches of 100,000 draws), with the class probabilities as one-dimensional integrals on a
  grid; the engine side runs 16 independent chains of 100,000 kept draws. Compared: the posterior of the 2^D tree structures, the
  posterior means of the 3 class probabilities at both predictor values, and for the full covariance E(Sigma[1, 2]) and
  E(Sigma[2, 2]). z combines the standard errors of both sides. Result: `results/exact_check.txt`.
- `../study_multiclass.R`: the components `sim-multiclass`, `bench-multiclass` and `bench-multiclass-letters` of the calibration
  study (`calibration/run_study.R`, run on CI by `.github/workflows/calibration-study.yml`, reported by `analyze_study.R`). See the
  header of that file for the simulations, datasets, methods and metrics.
- `results/smoke-*.csv` and `.log`: a local run of the three components at reduced size (50 trees, 100 burn-in, 2 chains, 1
  replicate, 2 folds, 300 training rows in the simulations, at most 600 rows of real data), to check that they run and for first numbers.
  The full-size run is the CI's.

## Literature read before choosing the sampler

- Kindo, Wang & Pena (2016) fit MPBART by the marginal data augmentation of Imai & van Dyk (2005) with the trace restriction on
  Sigma: each iteration rescales the utilities by a working parameter, but the trees are not rescaled with them.
- Xu, Hogan, Daniels, Kantor & Mwangi (2025, JCGS; package GcompBART, GitHub only) propose two variants ([P1], [P2]) that fit the
  trees to the normalized utilities, show that their lag-one autocorrelations are no larger than KD's, and report that KD is sensitive to
  the reference level and to class imbalance. All three are partially marginalized samplers whose normalizing step keeps the trees fixed.
- Murray (2021, JASA) notes that MPBART needs a reference category and a covariance prior, "neither of which is easy or
  inconsequential", and that Kindo et al.'s package "routinely crashed" in his simulations.

Decision: with Sigma = I there is nothing to normalize (one forest per class, truncated-normal utilities, no reference). For the full
Sigma, the parameterization of McCulloch, Polson & Rossi (2000), with Sigma[1, 1] = 1 fixed and Sigma = [1, gamma'; gamma, Phi + gamma
gamma'], has conjugate full conditionals (gamma normal, Phi inverse Wishart), so every step is an exact Gibbs step and the sampler can
be checked against an exact posterior, which a working-parameter step that leaves the trees alone could not guarantee. mpbart 0.2
(archived from CRAN) does not compile with the current R (the LAPACK calls lack the FCONE string-length arguments), and GcompBART
is not on CRAN, so neither is in the comparison.

## Results

Exact check (`results/exact_check.txt`: 32 chains of 100,000 kept draws, 1,000,000 prior draws on the exact side;
`results/exact_check_seed2.txt`: other seeds on both sides, 2,000,000 prior draws). Pass rule as in `exact_check.R`: mean z^2 < 2.5
and every |z| < 5.

- Sigma = I: the posterior of the 8 structures and the 6 class probabilities agree (mean z^2 1.92 with 16 chains and 1.75 with 32, in two runs of the
  engine against the same exact side, largest |z| 3.0); in both runs the engine's P(c | x = 0.1) and P(a | x = 0.9), a symmetric pair,
  were 0.0006-0.0008 above the exact value. With other seeds on both sides and twice the prior draws
  (`exact_check_seed2.txt`) the exact values moved to the engine's (P(c | x = 0.1) 0.15525 exact, 0.15530 engine): the earlier gap was
  Monte Carlo error of the exact side, whose batch standard errors had understated it. Rerun: ok, mean z^2 1.25, largest |z| 2.78.
- Full Sigma: the first version of the probabilities used one set of 500 normal vectors for every posterior sample, and failed (mean
  z^2 73, |z| up to 20: biases of 0.009 in the class probabilities, while the structures and E(Sigma) agreed). With normal vectors drawn
  for each sample: mean z^2 2.59, largest |z| 4.1 (P(b | x = 0.1): 0.3442 against 0.3428); structures and E(Sigma[1, 2]), E(Sigma[2, 2])
  agree (|z| <= 1.7). Rerun with other seeds and 2,000,000 prior draws (`exact_check_seed2.txt`):
  ok, mean z^2 1.16, largest |z| 2.24 (E(Sigma[1, 2])); every class probability within |z| 1.6.

Smoke runs of the study (`results/smoke-*.csv`) are summarized in FINISHED.md, 2.3.0, "Multiclass classification".
