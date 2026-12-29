# Why updates lose accuracy when an important predictor starts to vary late (2026-12-29)

**Cause: the split probabilities of the sparse prior.** `sparse = TRUE` is the default, so it was on in the benchmark. `bart_machine_update()` starts them from the splits of the old trees. A predictor that hardly varied in
the old records has no splits, so it gets a tiny probability; it is then hardly ever proposed, gets no splits, and its probability stays tiny. Whole chains go without it for hundreds of iterations. The old trees themselves do no harm.

**Simplest remedy: uniform split probabilities for the first 10 iterations of the update's burn-in.** It removes the loss at no cost in time. **Adopted on 2026-12-29** (44d3771f); the
text below is the study before that, with a prototype (`experiment.patch`), and "as it is" means the update before the repair.

All ratios are errors (RMSE of the true f; of y for real data) divided by those of a full fit, means of 24 or 32 replicates with 95% intervals. `few_of_many`: 1,000 records, 200 predictors, f = 4 x1 x2 + 2 cos(2 pi x3), chunks in the order of x1.

## Evidence (`mechanism.R`; 24 replicates)

The last of 5 chunks taken in from the same model in several ways, with every iteration kept:

| start of the last update | burn-in 25 | 50 | 250 | 1,000 | 4,500 |
|---|---|---|---|---|---|
| as it is | 1.32 | 1.30 | 1.20 | 1.07 | 1.01 |
| stumps instead of the old trees, old probabilities | 1.38 | 1.37 | 1.27 | 1.06 | 1.02 |
| old trees, uniform probabilities for 100 iterations | 1.13 | 1.09 | 1.01 | 1.01 | 1.02 |
| 5 sweeps that draw every tree from its root down | 0.98 | 0.98 | 0.99 | 1.00 | 1.01 |
| as it is, `sparse = FALSE` in both fits | 1.04 | 1.03 | 1.01 | 0.99 | 1.00 |

- **All or nothing.** In 12 of 24 replicates at least one of the 4 chains made no split at all on x1 in the 250 draws after a burn-in of 50, although chunks 2 to 5 cover x1 up to 1. The fewer the splits of the poorest chain, the larger the loss (rank
  correlation -0.72). R-hat of f is 1.41, against 1.23 of the full fit.
- **How rare x1 is.** At the end of the first model a predictor without splits has a prior probability of about 0.00025 (median), 20 times less than the uniform 1 / 200. An iteration draws a predictor in about 36 of its 50 tree steps (grow and change), so
  x1 comes up about once in 110 iterations per chain, and then with a random split value in one of the trees. An update with a burn-in of 50 has 300 iterations.
- **Where the error is.** At the ends of x1: the fit is flat in x1 (too high at the low end by 0.13 and too low at the high end by 0.15, against 0.03 and 0.04), mostly the interaction with x2.

Ruled out:

- **A bug.** After 4,500 iterations the update and the full fit agree in the error of f, the bias by fifths of x1, the number of splits, those on x1 and sigma, all within about two standard errors.
- **The old trees** (second row), and slow mixing as such (last row).
- **Drift as such.** In the order of the irrelevant x10 the ratio is 0.95, with random chunks 0.98, and with one drifted update after a first model of 80% of the records 0.99: that first model has seen enough of x1.
- **Long chains.** A full fit with as many iterations stays at 1.00 to 1.03.

## When it happens (`remedies.R`, whole sequences of updates with a burn-in of 50; fresh seeds, 32 replicates)

| | as it is | uniform for 10 | uniform for 25 | half uniform, 25 | 20% uniform, 25 |
|---|---|---|---|---|---|
| 3 of 20 predictors matter, drift | 0.99 [0.96, 1.02] | 1.01 | 0.99 | 1.00 | 0.99 |
| 3 of 50 | 1.18 [1.10, 1.27] | 1.02 | 1.02 | 1.01 | 1.00 |
| 3 of 200 | 1.43 [1.29, 1.58] | 1.02 [1.00, 1.05] | 1.03 | 1.02 | 1.02 |
| 3 of 200, 3,000 records | 1.60 [1.43, 1.78] | 1.03 [1.01, 1.05] | 1.03 | 1.04 | 1.04 |
| 3 of 500 | 1.29 [1.19, 1.41] | 1.05 [1.04, 1.07] | 1.07 | 1.05 | 1.06 |
| 3 of 200, x1 constant before the last chunk | 2.59 [2.45, 2.74] | 1.05 [1.00, 1.11] | 1.04 | 1.05 | 1.15 |
| 15 of 200, linear | 1.06 [1.03, 1.08] | 1.05 | 1.06 | 1.06 | 1.05 |
| Friedman, 5 of 10 / 5 of 100 | 1.04 / 1.06 | 1.05 / 1.04 | 1.05 / 1.04 | 1.05 / 1.05 | 1.04 / 1.06 |
| classes, 5 of 100 | 0.94 [0.92, 0.97] | 0.99 [0.97, 1.01] | 1.02 | 0.99 | 0.98 |
| `concrete` / `parkinsons` / `wine_white`, drift | 0.99 / 0.89 / 1.00 | 0.98 / 0.82 / 1.00 | 0.99 / 0.84 / 1.00 | 0.99 / 0.82 / 1.00 | 0.99 / 0.82 / 1.00 |
| random order: 3 of 200, 5 chunks | 1.00 [0.98, 1.02] | 1.02 [1.00, 1.04] | 1.04 [1.02, 1.06] | 1.02 | 1.02 |
| random order: 3 of 200, 20 chunks | 1.02 [1.00, 1.04] | 1.06 [1.03, 1.08] | 1.08 [1.05, 1.10] | 1.06 | 1.04 |
| random order, 20 chunks: Friedman 10 / 100, `concrete`, `parkinsons` | 1.08 / 1.09 / 0.99 / 0.76 | 1.09 / 1.09 / 0.99 / 0.73 | 1.09 / 1.10 / 0.99 / 0.73 | 1.08 / 1.09 / 0.99 / 0.72 | 1.09 / 1.08 / 0.99 / 0.72 |

- **Expect it when three things meet:** few of many predictors matter (from about 50 predictors on, with 3 that matter), one of them hardly varies or has hardly any effect in the first records, and later records make it matter.
  With more predictors that matter (Friedman, 15 of 200) the probability of an unused one stays larger and the loss is not seen. No real data set here showed it.
- **More records do not help** (3,000 records: 1.60).

## Remedies

- **Uniform probabilities at first** cost no time (the last update takes 0.64 to 0.81 of a full fit, as before) and work in every bad case. They cost a little where the old probabilities were right: 3 of 200 in random order, 1.02 instead
  of 1.00 with 5 chunks and 1.06 instead of 1.02 with 20. 10 iterations cost less than 25, and mixing with the old probabilities is no better.
- **Drawing the trees from the root down** (`remedies.csv`, 24 replicates) works as well with 1 sweep as with 5, but scores every predictor at every node: with 200 predictors the last update took 5 times as long as a full fit
  (1 sweep) and 25 times (5 sweeps). It was also worse than the update as it is with 15 of 200 (1.12 against 1.06) and on Friedman #1 with drift (1.08 to 1.09 against 1.04).
- **A burn-in of 500** helps only in part (1.06 with 3 of 200, 1.85 if x1 was constant) and takes 1.3 to 1.9 times as long as a full fit.
- **R-hat as a warning** is weak: a chain that never splits on x1 raises it, but if all 4 chains miss x1 they agree.

## The update as adopted (`results/adopted.csv`; 32 replicates, seeds that were not used before)

| | before | prototype | adopted |
|---|---|---|---|
| 3 of 50, drift | 1.18 [1.10, 1.27] | 1.02 [1.00, 1.04] | 1.01 [0.99, 1.03] |
| 3 of 200, drift | 1.43 [1.29, 1.58] | 1.02 [1.00, 1.05] | 1.02 [1.00, 1.03] |
| 3 of 500, drift | 1.29 [1.19, 1.41] | 1.05 [1.04, 1.07] | 1.06 [1.04, 1.08] |
| 3 of 200, x1 constant before the last chunk | 2.59 [2.45, 2.74] | 1.05 [1.00, 1.11] | 1.08 [1.03, 1.12] |
| 3 of 200, random order, 5 / 20 chunks | 1.00 / 1.02 | 1.02 / 1.06 | 1.01 [0.99, 1.03] / 1.05 [1.03, 1.07] |

It does what the prototype did. In a burn-in of 20 or less the probabilities are equal for (burn-in - 1) / 2 iterations, rounded down, so that they are always drawn before the first draw that is kept; the prototype did not do that.
One replicate of 32 with the constant x1 still has a chain that makes less than one split per draw on it.

## What is not known

- The four variants with uniform probabilities were compared in one run, so the choice of 10 over 25 has no confirmation of its own; that 25 works was found in `remedies.csv` and confirmed with fresh seeds.
- Whether the length should follow the burn-in (10 of 50 here), and burn-ins other than 25 and 50 in whole sequences.
- Classification has one case only, without the severe loss.

## Files

`mechanism.R`, `remedies.R` (both with `common.R`), `analyze.R` (all tables; run it in this directory), `results/`. The runs need a private library with `experiment.patch`, which adds switches read from the environment to
`bart_chain.cpp` and changes nothing if they are not set; it applies to commit 4440eee6. `mechanism.csv` and `remedies.csv` were run before `DRIFT_MIX` was added to the patch, which the arms there do not use.
