# Two more rules for the end of the burn-in: opposite starts, and extrapolation (2026-12-30)

**Rule A, two starts: no.** Its assumption is false: no start that bartMachine offers approaches the posterior from the other side. Every start is off in nearly the same direction as the stumps, so the gap between the groups is mostly
smaller than the distance that is left. At the tolerance fixed beforehand (0.25 posterior SD) it also hardly ever stops on Friedman #1: 0% of the runs with 4 and 8 chains, 20% (SE 10%) with 16.

**Rule B, extrapolation: no.** The version that stops often enough stops too early in 13% (SE 5%), 21% (7%) and 29% (8%) of its stops with 4, 8 and 16 chains, where 5% is allowed. It says that sigma^2 and the number of leaves are within 0.25 SD of
their level; on Friedman #1 one of them was in truth 3 SD away, in every single stop. The approach slows down as it goes, so a fitted curve levels off too soon. Curves that allow for this practically never let the rule stop.

**Both together: no.** The pair behaves like rule A: 9% (SE 7%) stops on Friedman #1 with 16 chains.

**As a warning only: no.** At burn-in 250 rule A warns for practically every model. Rule B (8 chains) warns for 87% (SE 7%) of the fits on data where a longer burn-in would have helped, and in 51% (7%) where it would not.

## Against the conditions fixed beforehand (delta = 0.25)

| condition | C | A | B | A and B |
|---|---|---|---|---|
| a. stops within 16,000 in at least 80% of the runs, Friedman #1 / step | 4 | **0 / 0** | 0.93 (0.03) / 1.00 | **0 / 0** |
| | 8 | **0 / 0.08 (0.05)** | 1.00 / 1.00 | **0 / 0.08 (0.05)** |
| | 16 | **0.20 (0.10) / 0.48 (0.17)** | 1.00 / 1.00 | **0.09 (0.07) / 0.48 (0.17)** |
| b. at most 5% of the stops with a bias above 1.5 delta, all data | 4 | no stops | **0.13 (0.05)** | no stops |
| | 8 | 0 | **0.21 (0.07)** | 0 |
| | 16 | 0 | **0.29 (0.08)** | 0 |
| c. coverage of f within 0.93 to 0.98 / interval score relative to burn-in 250 | 4 | - | 0.97 / 0.98 | - |
| | 8 | 0.98 / 0.98 | 0.98 / 0.99 | 0.98 / 0.98 |
| | 16 | 0.98 / 0.99 | **0.99** / 0.99 | 0.98 / 0.99 |

A is `t_top_corrected` with `num_warm_start = 60` as the second start; B is `exp1_half` (section 2). Failed conditions are in bold. The coverage is the mean over the stops on simulated data. With 16 chains the default burn-in covers about 0.99 already.

## 1. The first check: do two starts come from opposite sides?

No. "Projection" is the bias of the second start along the bias of the stumps: 1 means the same bias, 0 none in that direction, below 0 the opposite side. "Bias, half and half" is the bias of the average of both groups, which must not be larger than the
gap if the rule is to mean anything. Root mean square over 100 training rows, in posterior SDs, over the last window; pilot data, mean of 2 data sets (Friedman #1, step), 1 for auction.

| data, iteration | start | bias, stumps | bias, this start | projection | gap | bias, half and half |
|---|---|---|---|---|---|---|
| Friedman #1, 250 | 5 warm iterations | 0.39 | 0.39 | 0.91 | 0.22 | 0.37 |
| | 15 | | 0.30 | 0.73 | 0.18 | 0.33 |
| | 60 | | 0.20 | 0.44 | 0.23 | 0.29 |
| | trees from the prior | | 0.37 | 1.00 | about 0 | 0.38 |
| Friedman #1, 2,000 | 60 warm iterations | 0.18 | 0.13 | 0.62 | 0.09 | 0.15 |
| step, 250 | 60 | 0.48 | 0.28 | 0.41 | 0.34 | 0.35 |
| | trees from the prior | | 0.51 | 1.09 | about 0 | 0.50 |
| step, 2,000 | 60 warm iterations | 0.17 | 0.14 | 0.70 | 0.11 | 0.15 |
| auction, 250 | 60 | 7.38 | 0.62 | 0.02 | 7.25 | 3.78 |
| | trees from the prior | | 7.28 | 0.98 | 0.92 | 7.32 |

- **By the criterion fixed before** (half and half above 1.5 times the gap, at the Friedman and step checkpoints where that bias is above 0.25): 9 of 10 checkpoints fail with 5 warm iterations, 7 of 10 with 15, 10 of 10 from the prior, 1 of 5 with 60. So 60 was the only start not ruled out.
- **On the new data** (21 regression data sets, 60 warm iterations): at the 72 checkpoints with a bias above 0.25 the projection was never negative. The bias was larger than the gap at 63 of them and above 1.5 times the gap at 43.
- **sigma^2** is too large from every start (Friedman #1 at 250: 5.3 SD for stumps, 2.4 for 60 warm iterations).
- **The number of leaves** is the only quantity that ever differs in sign, but not usefully. On Friedman #1 the chains from stumps have *too many* leaves by iteration 250, not too few. On low-noise data every start has too few.
- **A properly overgrown start needs engine code.** R has no argument to start from given trees, to continue a chain, or to give the burn-in another tree prior. The warm start draws trees from about their conditional distribution, so it is a better start and not an opposite one.

What the gap measures is how much further along the warm start is, not how far both have to go.

## 2. Rule B: why the extrapolation fails

The assumption to be tested was that sigma^2 and the leaves do not settle long before f(x). In units of their own posterior SDs that holds nearly everywhere: sigma^2 is further from its level than f is. What fails is the curve.
Distance from the reference over the 250 iterations after the checkpoint, mean of the data sets:

| data | sigma^2 at 250, 2,000, 16,000 | leaves | f |
|---|---|---|---|
| Friedman #1 | 3.3, 1.2, 0.3 | 1.5, 0.8, 0.2 | 0.30, 0.15, 0.07 |
| step | 0.9, 0.2, 0.0 | 0.1, 0.0, 0.0 | 0.51, 0.29, 0.07 |
| p = 50 | 1.7, 0.4, 0.1 | 0.4, 0.2, 0.1 | 0.25, 0.10, 0.03 |
| auction | 164, 10, 1.2 | -5.5, -1.0, 0.5 | 4.2, 0.77, 0.20 |
| energy | 10, 6.4, 1.6 | -4.3, -3.0, -0.9 | 1.8, 1.1, 0.28 |
| airfoil | 13, 5.4, 1.5 | -3.5, -1.6, -0.3 | 0.95, 0.47, 0.15 |
| space_ga | 7.6, 4.0, 1.2 | -1.6, -0.7, -0.3 | 0.55, 0.32, 0.11 |
| linear, classification | 0.0 | 0.0 | at most 0.06 |

- The distance falls by a constant factor per *doubling* of the iterations, about like a power of the iteration number. At every time an exponential fits the recent past and promises a level that is not there.
- When the rule stopped, its claim (within 0.25 SD) was off by more than half, that is above 0.375, in 64% (SE 9%) of the stops with 8 chains and 68% (9%) with 16: all stops on Friedman #1, p = 50, auction, airfoil, energy and space_ga. The mean true distance was 3.0 SD on Friedman #1 and 3.8 to 5.0 on the four low-noise data sets.
- On **step** the summaries are nearly settled while f is still 0.2 to 0.5 SD off, so there the assumption itself is weak.
- **More chains make it worse**: they shrink the standard error of a wrong curve.

| model of the decay | Friedman #1 stops, C = 4 / 8 / 16 | step | too early, all data |
|---|---|---|---|
| `exp1_half`: one exponential, time scale up to half the iterations | 0.93 / 1.00 / 1.00 | 1.00 / 1.00 / 1.00 | 0.13 / 0.21 / 0.29 |
| `exp1`: up to 4 times the iterations | 0.47 / 0.76 / 0.95 | 0.23 / 0.15 / 0.26 | 0.16 / 0.26 / 0.27 |
| `exp2`: two time scales; `power`: a power law | together with step at most 0.01 | | 0 to 0.01 |

This is a matter of what the data can tell. A decay as slow as the chain is long cannot be told from a level, so how far there is to go is decided by the slowest time scale that one allows, not by the draws. The synthetic check showed it before any BART chain was looked at.

## 3. Every condition, delta = 0.25

Stops (SE), median stop, share of stops that were too early, RMSE of the stops relative to a burn-in of 250 with the same number of chains (y for real data, f for simulated). Eight chains; in brackets 16.

| data | A: stops | A: median | A: RMSE | B: stops | B: median | B: too early | B: RMSE | RMSE with 4,000, C = 8 |
|---|---|---|---|---|---|---|---|---|
| Friedman #1 | 0 (0.20) | - (16,000) | - (1.20) | 1.00 (1.00) | 250 (250) | 0.10 (0.18) | 1.01 (1.01) | 1.12 |
| step | 0.08 (0.48) | 16,000 (16,000) | 0.92 (0.97) | 1.00 (1.00) | 500 (250) | 0.62 (0.80) | 0.96 (0.98) | 0.93 |
| linear | 0.84 (1.00) | 4,000 (500) | 0.99 (0.99) | 1.00 (1.00) | 250 (250) | 0 (0) | 1.00 (1.00) | 0.99 |
| classification | 0.90 (1.00) | 8,000 (500) | 1.01 (1.01) | 1.00 (1.00) | 250 (250) | 0 (0) | 1.00 (1.00) | 1.02 |
| p = 50 | 0 (0.73) | - (8,000) | - (1.05) | 1.00 (1.00) | 250 (250) | 0 (0) | 1.00 (1.00) | 1.04 |
| auction | 0 (0) | - | - | 0.99 (1.00) | 4,000 (4,000) | 0.54 (0.81) | 0.48 (0.42) | 0.48 |
| airfoil | 0 (0) | - | - | 0.77 (0.94) | 4,000 (2,000) | 0.59 (0.74) | 0.91 (0.90) | 0.90 |
| energy | 0 (0) | - | - | 0.06 (0.09) | 6,750 (8,000) | 0.62 (0.92) | 0.87 (0.91) | 0.85 |
| fish toxicity | 0 (0.98) | - (2,000) | - (1.00) | 1.00 (1.00) | 1,500 (750) | 0 (0) | 1.00 (1.00) | 1.00 |
| space_ga | 0 (0) | - | - | 0.93 (0.99) | 1,000 (1,000) | 0.36 (0.37) | 0.99 (0.98) | 0.98 |
| German credit | 1.00 (1.00) | 2,500 (375) | 1.00 (1.00) | 1.00 (1.00) | 250 (250) | 0 (0) | 1.00 (1.00) | 1.00 |

Work (iterations of all chains, burn-in included, relative to a burn-in of 250; a run that does not stop costs 16,000 per chain), mean over the 11: A 33, 36 and 33 times with 4, 8 and 16 chains, B 11, 9 and 9 times. On one core Friedman #1 with 8 chains takes about 0.7 s by default and 28 s with rule A.

**Other tolerances** (`results/conditions.csv`): at 0.15 rule B is too early in 34 to 51% of its stops. At 0.5 it is too early in 3, 8 and 10%.

**The one lead, and not a result**: rule A at the secondary tolerance 0.5 with 16 chains stopped in all runs on Friedman #1 and step, was too early in 1.1% (SE 0.8%) of its stops, and covered 0.98 with an interval score of 0.98. I would not build on it, for four reasons:

- The bias limit is then 0.75 SD, which the default burn-in already meets in 8 of the 11 conditions, so condition b can hardly fail.
- On energy, where it could, 24% of the stops were too early.
- It made Friedman #1 8% worse (SE 1%) and step 7% better (2%).
- It works by having little noise, not by a gap that bounds the bias. With 8 chains it stopped in none of the runs on the four low-noise data sets and almost none on Friedman #1.

## 4. As a warning for a fit with the default burn-in

Share of fits that would be warned, at burn-in 250 and delta 0.25. "Helped": a burn-in of 4,000 lowers the RMSE by more than 2% (10 of 29 data sets: auction, airfoil, energy, three of step, and one of linear, by chance as its bias is 0).

| rule | C | warned where it helped | warned where not |
|---|---|---|---|
| A | 8 | 1.00 | 1.00 |
| | 16 | 0.97 (0.03) | 0.91 (0.04) |
| B | 8 | 0.87 (0.07) | 0.51 (0.07) |
| | 16 | 0.74 (0.11) | 0.31 (0.08) |

Rule B does catch the cases where 250 iterations are far too few: it warned in at least 99% of the fits on auction, airfoil and energy. It also warned in 99% or more on space_ga (gain 2%) and 83% on fish toxicity (no gain), and in 34% on Friedman #1, where following the advice costs 12%.
A warning only for low-noise data may be a better idea than a test of convergence; that was not studied.

## 5. The rules' code on synthetic chains

- **A**: with a true gap of exactly delta, `t_top_corrected` passes at most 1.0% of the looks (nominal 0.7%) and `t_top` 0.7%; at 1.5 delta at most 0.2%. Two groups that never meet never pass. Two groups with the same bias of 1 SD pass as often as two without any: the rule cannot see it, and this is the case that BART presents.
  Without any gap it needs a noise SD of a chain's window mean of about 0.1 (8 chains) to 0.3 (16 chains, sometimes).
- **B**: where the curve is an exponential the limit about holds (at 1.5 delta it passes at most 0.5% of the looks with 8 and 16 chains, 5% with 4). With a slow second phase `exp1` and `exp1_half` pass in 94 to 100% of the looks
  while the distance is still 1 SD, and with a power law in 19 to 84%, as the BART chains then showed. (Rerun after the main run with the final code; `exp1_half` was not in the first version.)

## What was run

- **Pools**: 64 chains from stumps and 32 with 60 warm iterations per data set, 16,250 iterations, `num_burn_in = 60` for both, so that the sparse prior starts to learn at iteration 31 in both. 29 data sets: Friedman #1 and step (n = 1,000; 4 each), linear (n = 200), binary Friedman and a new function with p = 50 (n = 500; 3 each), and 2 random
  splits each of auction_verification, airfoil_self_noise, energy_efficiency, QSAR_fish_toxicity, space_ga and German credit. Pilot: 5 other data sets with all four second starts.
- **Reference**: 16 or 32 chains of 100,000 iterations (pilot: 200,000), second half, half of them from stumps and half with 15 warm iterations. Bias estimates subtract the noise of pool and reference.
- **Rules**: 64 random groups of 4, 8 and 16 chains per data set, 7 looks at 0.05 / 7. A uses 100 training rows and the second half of the iterations so far. B uses sigma^2 and the number of leaves (leaves alone for classification) from a sixteenth of the iterations on, with an upper limit from resampling chains; for A and B together the half that started from stumps.
- **Standard errors** of rates count disjoint groups only and are at least the spread between data sets; those over all data are jackknifed over the 29 data sets.

**Fixed before any BART result** (commit a83e578d): deltas, C, looks, conditions, data, the criterion of the first check, A's limit, and what "helped" means. `exp1_half` was added after the synthetic check and before BART chains were looked at.
**Chosen after the pilot** (commit c447f8a4): `exp1_half` as the primary model of B, since the others hardly stop, the start with 60 warm iterations (by the criterion), and shorter references. **Added after the results**: `tables.R` (true distance of the summaries at the stop, rates over all data).

## Flaws of the design

1. **Rule A tests agreement of the starts, which the wanted property does not follow from** unless they are on opposite sides. A check that fails for every available start should have ended rule A; it went on only because my criterion was the weaker one, bias against gap. The main run confirms the first check.
2. **1.5 delta is a loose limit where the bias is small from the start.** On Friedman #1, linear, classification, p = 50, fish and credit the bias at 250 is below or about 0.375, so stops there can hardly be too early. All of rule B's early stops come from the other data and one of the four Friedman sets; with 8 chains it is 21% overall and 36% on Friedman #1 and step.
3. **Condition a rewards stopping, not being right**, which is how rule B passes it.
4. **Less bias is not better prediction**: Friedman #1 again loses 11 to 20% with 16,000 iterations, and energy gains 20 to 23%.

## Limits

- The reference on auction, energy, airfoil and space_ga is itself uncertain: noise of 0.10 to 0.16 SD (subtracted), and the two starts still differ by up to 0.24 SD. Early rates near the limit are uncertain there. Counting only stops above the limit by two SE, rule B is still too early in 9, 16 and 24% of its stops.
- 2 to 4 data sets per function. For C = 16 a data set has 4 disjoint groups, so the rates of one condition have standard errors up to 0.17.
- Coverage and interval score on 80 new rows of the simulated data only. For classification the RMSE is that of the probability on the same rows; for German credit the Brier score is taken at the mean of the latent scale.
- Not done: the mean squared residual as a third summary (sigma^2 carries nearly the same information), 200 trees, larger n, and any engine change, so a truly overgrown start remains untested.

## How to rerun

    R_LIBS=<library> calibration/two_starts/first_steps.sh <raw dir> <data dir of ../stationary_prior/fetch_data.R>   # synthetic check, first check
    R_LIBS=<library> calibration/two_starts/run_main.sh <raw dir> <data dir>                                          # chains, rules, results/main.txt
    scripts/dev/compute_slot.sh Rscript calibration/two_starts/tables.R <raw dir>/units <raw dir>/main_out calibration/two_starts/results

36 minutes for the first check, 1 h 24 min of fits and a few minutes of analysis, 6 processes, 0.5 GB raw. Finished units are kept. The library was 2.4.0 at f71e466c (`results/run_info.txt`).

Files: `rules.R` (the rules), `check_synthetic.R`, `cells.R` (data), `chains.R` (fits), `load.R`, `first_check.R`, `analyze.R` (rules on groups, truth), `summarize.R` and `tables.R` (tables), `plan_*.csv`, `results/` (`first_check` pilot, `main_starts` the same on the main data, `rules`, `conditions`, `truth`, `summaries_left`, `warning`).
