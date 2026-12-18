# Why sigma^2 drifts down as the burn-in grows (2026-12-18)

**Question** (from the bindings session): on Friedman #1 data with n = 200, p = 10 (5 noise), true sigma^2 = 1 and the defaults
(50 trees), the draws of sigma^2 fall as the burn-in grows and the chains disagree: mean sigma^2 per chain 0.95 0.98 0.87 0.97
after 250 burn-in iterations, 0.83 0.63 0.67 0.81 after 2,000 and 0.52 0.73 0.57 0.57 after 5,000. Is it (a) a sampler
bug, (b) the posterior of sigma^2 really being far below 1, which the chains reach only slowly, or (c) something else?

**Answer: (b).** The sampler is right. The posterior of this model fits part of the noise, and the chains get there slowly
from their start at stumps. The default short burn-in stops them early, and that predicts better.

1. **Reproduced exactly**, with the same numbers in 2.1.0 and 2.2.0 (`mix.R`, `results/mix_2.*.txt`). It is not new.
2. **Where sigma^2 settles.** Eight chains of 200,000 iterations (`m50_long`): sigma^2 falls for 10,000 to 25,000 iterations
   and then stays near 0.56. The chain means of the second half are 0.52 to 0.59, so the chains agree once they get there.
   **The trees do not grow:** about 125 leaves in all at the start, 123 at the end. The guess "trees keep growing and absorb noise"
   is wrong about the size. The trees rearrange to fit noise. Within a chain, sigma^2 and the number of leaves are only weakly
   related (correlation -0.24).
3. **The sampler passes an exact check of sigma^2 with several trees.** `../stationarity/exact_check.R` has one tree and never looks
   at sigma^2. The new `../stationarity/exact_check_sigsq.R` enumerates every combination of 2 (and 3) trees on its 6 records,
   computes the posterior of the trees and of sigma^2 exactly, and compares 16 chains of 200,000 draws with it. Checked: the
   marginal frequencies of each tree, those of the pairs, the 10 decile cells of sigma^2 and E(sigma^2 | y). One tree, two trees,
   two trees with little noise and dispersed starts pass with seeds 1-16, or are borderline (dispersed starts: mean z^2 of the
   deciles 2.64 against the limit of 2.5), and all pass with seeds 101-116. Three trees passed with seeds 1-16 (mean z^2 0.68),
   failed with seeds 101-116 (3.71, largest |z| 3.8), and passed with 32 chains of 400,000 draws, seeds 201-232 (1.04, largest |z| 1.7;
   E(sigma^2 | y) 0.05851 exact, 0.05853 in the chains). So that failure was chance, as the cells are few and correlated. For two
   trees, E(sigma^2 | y) is 0.06076 exact against 0.06085 and 0.06072 in the chains. The first run "failed" on every decile test
   because the exact CDF was computed on a grid shifted by half a cell; the script now corrects that (`results/exact_check_sigsq_*.txt`).
4. **Other BART implementations drift the same way**, on the same data (n = 200, 50 trees, same priors as far as the packages
   allow). The level depends on the candidate split values, which are part of the prior:

   | sampler | split values | sigma^2, first 2,500 sweeps | sigma^2, second half of the chains |
   |---|---|---|---|
   | bartMachine | all data values (default) | 0.76 | 0.56 (200,000 sweeps), 0.58 (50,000) |
   | bartMachine | `num_cuts = 100` | 0.84 | 0.66 |
   | dbarts | grid of 100 (default) | 0.85 | 0.69 (200,000 sweeps) |
   | dbarts | all data values (`usequants = TRUE, numcut = 1000`) | 0.79 | 0.61 |
   | BART::wbart | grid of 100 (default) | 0.98 | 0.78 (200,000 sweeps) |

   With the same kind of split values, bartMachine and dbarts end close to each other (0.66 and 0.69; 0.58 and 0.61). wbart ends
   higher, and it mixes the most slowly. We did not pin down which detail of its sampler or prior causes that.
5. **What it costs.** Over 20 data sets with n = 200 (`drift_reps.R`, `results/reps_n200.csv`), 20,000 burn-in iterations instead of
   250 move the mean sigma^2 from 0.96 to 0.59 and the coverage of 95% prediction intervals from 0.964 to 0.922 (paired
   difference -0.043, SE 0.005), and make the RMSE of f 2.5% worse (SE 1.2%). With n = 1,000 (10 data sets) the RMSE is 13.5% worse
   (SE 1.3%) and the coverage falls from 0.972 to 0.940. On one such data set BART::wbart gets 18% worse too (0.467 to 0.553), and
   bartMachine's 50 trees at n = 5,000 get 14% worse (0.266 to 0.304).
6. **Effect of the options** (n = 200 unless stated; first 2,500 sweeps -> second half of 50,000):
   - `sparse = TRUE`: 0.70 -> 0.60. Lower RMSE throughout (1.06 -> 1.09 against 1.20 -> 1.25), but it drifts the same way.
   - `sample_k = TRUE`: 0.81 -> 0.59. The same drift.
   - `num_trees = 200`: 0.48 from the start and throughout. The chains reach the posterior quickly, and the coverage stays at 0.946.
     Over 20 data sets the burn-in makes no difference (coverage 0.958 and 0.955, RMSE ratio 0.986). Not so at n = 1,000:
     0.69 -> 0.59 and RMSE 9% worse.
   - `nu = 10, q = 0.75` (bartMachineCV's third prior on sigma^2): 1.20 -> 1.11. Coverage 0.961 -> 0.949, and over 20 data sets
     0.980 and 0.972. At n = 1,000 the RMSE still gets 11% worse.
   - more data: n = 1,000 1.07 -> 0.90; n = 5,000 1.16 -> 1.09. There 50 trees underfit, so sigma^2 stays above 1, but it still
     falls and the RMSE still rises.
   - `num_warm_start` was not run here. It starts from trees grown from the root, which fit more at once, so it should reach the
     low level sooner.

## What follows

- No bug to fix. The engine is unchanged by this study.
- **The default burn-in stays at 250.** A longer one brings the chains to the posterior, which predicts worse here. The same holds for
  the advice "R-hat of sigma^2 too large: lengthen the burn-in". Lengthening is right for MCMC, and it moves the estimate toward the
  posterior, but it can lower accuracy and coverage. The vignette's section on chains says this now, with these numbers.
- **Proposed, not done** (ROADMAP item in `changes/v2.3.0-defaults.md`): study whether the default prior should change (more
  trees, or a prior on sigma^2 like nu = 10, q = 0.75), or whether convergence diagnostics should be reported for f(x) and held-out
  error rather than for sigma^2. This needs the calibration study with long chains on all components, not one function.

## Files

- `mix.R`: the bindings session's script (burn-in 250 / 2,000 / 5,000, 4 chains).
- `drift_long.R`: one long run, `<out.rds> <n> <num_trees> <iterations> [chains] [R list of options] [bartMachine|wbart|dbarts]`. It records
  the whole sigma^2 and leaf-count record, and per window of 2,500 sweeps the test RMSE of f, the coverage of 95% prediction
  intervals and the chain means of sigma^2.
- `drift_reps.R`: burn-in 250 against 20,000 over many data sets, for the defaults, 200 trees, nu = 10 / q = 0.75 and `sparse`.
- `run_all.sh`: every run, under one compute slot. `summarize.R`: the tables above from its outputs.
- `results/long_chains.csv` (all windows of all runs), `results/reps_n200.csv`, `results/reps_n1000.csv`, `results/mix_*.txt`.
- Engine: 2.2.0 (commit 80fe789). BART 2.9.x and dbarts from the machine's default library; wbart and dbarts ran their chains one
  after the other on one thread.
