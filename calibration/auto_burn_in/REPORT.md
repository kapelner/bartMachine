# Can BART's burn-in end by itself? (2026-12-29)

**Verdict: don't build it.** The test is statistically honest, but it does nothing useful for BART:

- **With 4 to 16 chains and delta = 0.1 it never stopped**, in any of five settings, within 16,000 iterations. With delta = 0.25 it never stopped on Friedman #1 or the step function either. On Friedman #1 it would need about 270
  chains for delta = 0.1, and about 46 for 0.25, even if nothing drifted any more. What stops it is slow mixing, not drift.
- **It stopped only where nothing was needed**: on the easy linear data and the classification data, whose chains were already close to the reference at iteration 250. There it burned in for 2,000 to 16,000 iterations on average (C = 8 and 16) instead of 250, for the same accuracy.
- **Where it never stops, the result is a burn-in of 16,000**, which predicts Friedman #1 16% worse (SE 0.7%) than the default. It helps on the step function (9% better, SE 2.1%). A convergence test cannot tell these two apart.
- Making it easier to pass (delta = 0.5 with many chains) makes it stop while the draws are still far from the reference on the step function.

R-hat rules are no way out: 1.01 is reached only on the linear data, and there in 16 to 30% of the runs; 1.05 and 1.1 are reached on the same two easy settings and hardly anywhere else (at most 10% of the runs on the step function).

## What was run

Five cells, 4 simulated data sets each, 64 independent chains of 16,250 iterations per data set, and 16 reference chains of 200,000 iterations (second half used). Default settings otherwise (50 trees).

| cell | data | n |
|---|---|---|
| friedman | Friedman #1, p = 10, noise SD 1 | 1,000 |
| dense | the same with `sparse = FALSE` | 1,000 |
| step | step function, p = 10, noise SD 1 | 1,000 |
| linear | linear, p = 10, noise SD 0.5: the easy case | 200 |
| class | binary response from Friedman #1, on the probit scale | 1,000 |

- **Rule**: as in ROADMAP.md: 50 training rows of f(x), plus sigma^2 in regression; checkpoints 250, 500, ..., 16,000; every quantity must pass at level 0.05 / 7. The posterior SD is estimated from the draws of the last window. At 16,000 without a pass it gives up and samples.
- **Windows**: `thirds` (second against last third; in the tables), `late` (third against last quarter), `doubled` (second quarter against second half). They behave alike (`results/rules.csv`).
- **R-hat**: the largest rank-normalised split R-hat of the same quantities over the second half of the iterations so far (at most 500 draws of each chain).
- **Groups**: each rule was applied to random groups of C chains from the pool (64 groups per data set; 24 for C = 32). Groups overlap, so standard errors of rates count only the disjoint ones (256 / C per cell). A rate of 0 therefore
  means below 0.05, 0.09, 0.17 and 0.31 (95% limits) for C = 4, 8, 16 and 32 in one cell.
- **After the stop**: 1,000 / C consecutive iterations of each chain, every 4th kept.
- **Sparse prior**: the split probabilities start to be updated after half of `num_burn_in`. The pool used `num_burn_in = 60`, so from iteration 31 instead of 126, and iterations are counted from the start. At iteration 250 the pool predicts like real default
  fits (RMSE of f 0.528 and 0.529 on friedman, 0.366 and 0.371 on step), so this did not matter here. `sparse = FALSE` gives the same conclusions.

The windows, delta, C, the R-hat limits and the cells were fixed before any result was seen. C = 32 and two softer versions (only half, or 90%, of the quantities must pass) were added after a small trial run had shown that the rule hardly ever stops.

## 0. Is the test itself right?

Yes (`check_synthetic.R`, AR(1) chains with a known drift). At a true drift of exactly delta it passes 0.000 to 0.013 of the time per look (nominal 0.007; the average with one quantity is 0.0068). At 1.5 delta it passes at most 0.001 of the time.

## 1. Does it stop?

Share of runs that passed at any checkpoint (SE), and the median checkpoint of those that did:

| cell | delta | C = 4 | C = 8 | C = 16 | C = 32 |
|---|---|---|---|---|---|
| friedman | 0.1, 0.25 | 0 | 0 | 0 | 0 |
| | 0.5 | 0 | 0 | 0 | 0.46 (0.18), 12,000 |
| dense | 0.1, 0.25 | 0 | 0 | 0 | 0 |
| | 0.5 | 0 | 0 | 0 | 0.25 (0.15), 12,000 |
| step | 0.1 | 0 | 0 | 0 | 0 |
| | 0.25 | 0 | 0 | 0 | 0.01 (0.04), 16,000 |
| | 0.5 | 0 | 0.02 (0.02), 16,000 | 0.37 (0.12), 8,000 | 0.94 (0.09), 2,000 |
| linear | 0.1 | 0 | 0 | 0 | 0.16 (0.13), 16,000 |
| | 0.25 | 0 | 0.18 (0.07), 16,000 | 0.84 (0.09), 8,000 | 0.97 (0.06), 4,000 |
| | 0.5 | 0.07 (0.03), 16,000 | 0.94 (0.04), 8,000 | 1.00, 2,000 | 1.00, 500 |
| class | 0.1 | 0 | 0 | 0 | 0 |
| | 0.25 | 0 | 0 | 0.53 (0.12), 16,000 | 1.00, 8,000 |
| | 0.5 | 0 | 0.90 (0.05), 16,000 | 1.00, 4,000 | 1.00, 1,000 |

Why: the difference of a chain's two window means has a large SD (in posterior SDs, the worst quantity), and on Friedman #1 it hardly falls with longer windows.

| cell | SD at 250 | SD at 16,000 | chains needed at 16,000 for delta 0.1 / 0.25 / 0.5, if there were no drift |
|---|---|---|---|
| friedman | 0.80 | 0.67 | 271 / 47 / 15 |
| dense | 0.79 | 0.65 | 260 / 45 / 14 |
| step | 0.84 | 0.59 | 222 / 39 / 13 |
| class | 0.75 | 0.24 | 39 / 10 / 5 |
| linear | 0.68 | 0.20 | 30 / 8 / 5 |

These numbers are too low in practice: they leave no room for chance in the average difference. The correction for 7 looks is not the cause: at 0.05 per look Friedman #1 would still need about 120 and 22 chains for delta 0.1 and 0.25.

## 2. Does it stop too early?

**By its own criterion, no.** No run stopped while the expected drift between the windows, estimated from the whole pool, was at least delta: 0 of 160 disjoint groups at C = 8 over the five cells (95% limit 1.9%), 0 of 80 at C = 16 (3.7%), against a nominal 5%.
Most of those runs never stopped, and in linear and class there was little drift to miss, so this is a weak test of the size; section 0 is the better one.

**By the distance from the posterior, sometimes.** Drift between two windows is not the distance still to go. Table: distance of E f(x) and sigma^2 from the reference, in posterior SDs, over the 250 iterations after the checkpoint (mean of 4 data sets).

| cell | root mean square at 250 | at 2,000 | at 16,000 | largest at 250 | at 16,000 (SE) | mean sigma^2 at 250, 16,000, reference | median variance ratio at 250, 16,000 |
|---|---|---|---|---|---|---|---|
| friedman | 0.55 | 0.24 | 0.07 | 3.2 | 0.36 (0.12) | 1.09, 0.92, 0.91 | 1.30, 1.05 |
| dense | 0.71 | 0.33 | 0.11 | 4.2 | 0.50 (0.13) | 1.18, 0.96, 0.93 | 1.40, 1.05 |
| step | 0.41 | 0.21 | 0.07 | 1.6 | 0.37 (0.15) | 1.00, 0.96, 0.95 | 1.15, 0.97 |
| linear | 0.01 | 0.01 | 0.00 | 0.11 | 0.10 (0.04) | 0.20, 0.20, 0.20 | 1.00, 0.99 |
| class | 0.04 | 0.01 | 0.01 | 0.17 | 0.14 (0.05) | - | 0.99, 1.00 |

The largest of 51 noisy distances is biased upward; the root mean square is corrected for noise.

With delta = 0.5 on step, the share of all runs that stopped with some quantity still at least 0.5 SD from the reference is 0.68 (SE 0.17) for C = 32 and 0.17 (0.09) for C = 16. Counting only distances that exceed 0.5 by two standard errors, it is 0.40 and 0.004.
The drift rate for the same runs is 0. The softer versions are worse: with half of the quantities, delta = 0.5 and C = 32 the rule stops friedman at 250 every time, where the largest drift is 1.3 SD.

## 3. R-hat rules

Share that stopped, and the median checkpoint (range over C = 4 to 32):

| cell | below 1.01 | below 1.05 | below 1.1 |
|---|---|---|---|
| friedman, dense | 0 | 0 | 0 |
| step | 0 | at most 0.004 | 0.10 (0.04) for C = 4, falling to 0; 16,000 |
| linear | 0.16 to 0.30; 16,000 | 1.00; 4,000 | 1.00; 2,000 |
| class | at most 0.004 | 0.96 to 1.00; 8,000 | 1.00; 4,000 (2,000 for C = 32) |

The median of the largest R-hat on Friedman #1 (C = 4) falls from 2.2 at 250 to 1.5 at 16,000. With 4 or 8 chains the R-hat rules at 1.05 and 1.1 stop earlier than the equivalence test. None of them stopped far from the reference in linear and class; the few stops on step
all had a quantity 0.25 SD or more away (point estimate).

## 4. Accuracy of the fits

RMSE of f on 250 new rows and coverage of the 95% credible intervals of f; ratios to a burn-in of 250 with the same chains (SE over 4 data sets). The equivalence test at delta 0.1 and 0.25 gives the last column in friedman, dense and step, because it gives up there; so do the R-hat rules, apart from a few stops on step.

| cell | C | RMSE, burn-in 250 | coverage | rule, delta 0.25: ratio, coverage | R-hat below 1.05: ratio, coverage | burn-in 16,000: ratio, coverage |
|---|---|---|---|---|---|---|
| friedman | 4 | 0.528 | 0.973 | 1.156 (0.007), 0.908 | the same | 1.156 (0.007), 0.908 |
| | 8 | 0.488 | 0.989 | 1.186 (0.013), 0.946 | the same | 1.186 (0.013), 0.946 |
| dense | 4 | 0.553 | 0.970 | 1.104 (0.015), 0.914 | the same | 1.104 (0.015), 0.914 |
| | 8 | 0.511 | 0.987 | 1.122 (0.023), 0.955 | the same | 1.122 (0.023), 0.955 |
| step | 4 | 0.366 | 0.977 | 0.914 (0.021), 0.974 | the same | 0.914 (0.021), 0.974 |
| | 8 | 0.363 | 0.982 | 0.904 (0.019), 0.980 | the same | 0.904 (0.019), 0.980 |
| linear | 4 | 0.228 | 0.988 | 1.003 (0.010), 0.986 | 0.995 (0.006), 0.988 | 1.003 (0.010), 0.986 |
| | 8 | 0.226 | 0.989 | 0.999 (0.014), 0.988 | 1.000 (0.010), 0.988 | 0.999 (0.014), 0.988 |
| class | 4 | 0.437 | 0.962 | 1.012 (0.012), 0.960 | 1.011 (0.011), 0.960 | 1.012 (0.012), 0.960 |
| | 8 | 0.433 | 0.965 | 1.019 (0.018), 0.962 | 1.015 (0.014), 0.964 | 1.019 (0.018), 0.962 |

- The row "C = 4, burn-in 250" is today's default. The loss on Friedman #1 agrees with `../stationary_prior/` (17% with a burn-in of 20,000).
- With the same 1,000 draws, more chains at burn-in 250 predicted Friedman #1 better: RMSE 0.528, 0.488, 0.464, 0.449 for C = 4, 8, 16, 32, though the intervals then cover too much (0.973 to 0.998). This was not the question here and
  costs one burn-in per chain, but it gained more than any stopping rule.

## Flaws of the design itself

1. **The power depends on how fast the chains mix, not on whether they still drift.** Slowly mixing chains, the ones the feature is meant for, are those it can never pass.
2. **Little drift between two windows is not little distance to go** (step above). A smaller delta would help but cannot be reached.
3. **"All 51 quantities must pass" keeps the level right but lets the slowest one decide.** Dropping quantities loses that protection (section 2).
4. **Convergence is not the aim of most users.** On Friedman #1 the draws closer to the posterior predict worse and cover less.
5. **With `sparse = TRUE` half of `num_burn_in` has a meaning**, which a burn-in of unknown length does not have. A built version would have to fix that point (for example iteration 125).

The worry about repeated looks is handled correctly by 0.05 / 7.

## Limitations

- Simulated data only, 4 data sets per cell, one n per function. On real data long chains did not hurt on average (`../stationary_prior/`), so the accuracy loss does not carry over everywhere; the lack of power was not checked there.
- The reference is itself uncertain in friedman, dense and step (largest standard error of a mean 0.07 to 0.21 SD, largest R-hat 1.04 to 1.46), so distances below about 0.3 SD cannot be resolved there.
- The drift in the pool has a standard error of about 0.06 SD, too large to judge delta = 0.1 on Friedman #1; as the rule never passed there, nothing depends on it.
- All chains start from stumps, the default. Chains stuck in the same wrong region cannot be seen by any of these rules, and here neither by the reference.
- Not run: larger n, `dispersed_starts`, `num_warm_start`, 200 trees, a cap above 16,000.

## How to rerun

    R_LIBS=<library> calibration/auto_burn_in/run_all.sh <raw results dir> calibration/auto_burn_in/results 4 64 16 200000
    calibration/auto_burn_in/summarize.R        # the tables, from results/

The fits took 1 h 39 min with 6 processes on a busy machine, the analysis 17 minutes, 1 GB of raw results. An interrupted run continues where it stopped. `check_synthetic.R` needs no fits. Provenance: `results/run_info.txt` (library: 2.3.1, commit 875387b5 with the uncommitted
edits of the async-build branch).

Files: `rules.R` (the test), `cells.R` (the data), `study.R` (the fits), `analyze.R` (the rules on groups of chains, the truth), `summarize.R`, `results/`.
