# A sampled number of trees (SizeBART, arXiv 2612.32372)? (2026-12-19 paper, studied 2027-01-02)

**Verdict: no option.** A prototype samples the right posterior, but fails the rule fixed beforehand. On 35 real data sets its error is 6.7% (SE 2.6) above that of 200 trees, no better than that of 50 trees, which take 2/3 of its time.
On simulated functions it is the best method by far (14% below 200 trees, SE 4.7), which is what the paper reports. The number of trees M hardly mixes within chains of the usual length.
What the real data ask for is simply more trees, and for that `num_trees` is enough.

## 1. Is there something to gain?

Yes, but always 200 trees already has it on real data. Log error ratio to always 50 trees, in % (SE over data sets), 12 replicates, all else the default, 4 chains (`RULE-1.md`, `sizes.R`, `results/sizes.txt`):

| number of trees | 35 real | 11 simulated | CPU to 50 trees (real) |
|---|---|---|---|
| 10 | +14.1 (4.4) | +18.9 (7.1) | 0.3 |
| 25 | +4.5 (1.5) | +2.0 (2.0) | 0.5 |
| 100 | -3.8 (1.3) | +1.8 (1.6) | 2.0 |
| 200 | -6.2 (2.2) | +7.0 (2.6) | 4.1 |
| cross-validated over 50, 200 | -5.9 (2.2) | +1.2 (1.0) | 18 |
| cross-validated over all five | -6.0 (2.2) | -1.2 (1.2) | 26 |
| fair hindsight: the best size on the other replicates | -5.6 (2.2) | -3.5 (1.5) | 3.4 |
| best in hindsight, an upper bound | -8.1 (2.2) | -6.1 (1.3) | 2.9 |

- The gain on real data is concentrated: 8 of 35 data sets gain more than 5%, three of them (361236, 361247, 361268) 35% or more. The typical one gains about 1%.
- Knowing the right size of each data set is worth nothing over always 200 on real data. On the simulated ones it is worth 3.5% over 50 trees.
- Coverage of y falls from 0.954 (50) to 0.948 (200) on real data; of f it is 0.978 and 0.987.
- The old runs of `../cv_grid_study/` (no sparse prior, 21 regression problems, `replay_cv_grid.R`) gave another sign: 200 against 50 trees +2.1% (1.5), cross-validation -0.5% (0.7), best in hindsight -1.5% (0.6); for 10 classification problems +0.6% (0.7). Half of those problems are
  simulated and the real ones are few.

ROADMAP.md lists "Ensemble-structure changes: infinite BART, which learns the number of trees" under "Not planned", without a reason of its own. This study gives one.

## 2. The paper

`PAPER.md`: the model, the moves, what is proven, and how it would fit here. The main point: the paper's "better than 50 trees in 17 of 18 settings" is against the package dbarts. Against its own sampler with 50 trees, which its supplement also tabulates, it is better in 8 of 18
(RMSE ratio 0.971, SE 0.019) at 1.07 times the time. It has two real data sets.

## 3. The prototype

`prototype.patch` (a new file `bart_size.cpp` and a few lines of `bart_chain`; switched on by an environment variable; `git apply` it on commit 681fce7b): M of 1 to 200 with the beta-binomial prior (1, 5), leaf variance V / M, for regression with a constant variance, with the
sparse prior. Moves: a tree without splits beside the tree in turn, a tree from the prior with the leaf values of a partner redrawn, and a split that leaves its tree to become a tree of its own, each with its reverse.
Written from the paper; the authors' code was not opened.

It samples the right posterior (`exact_size_check.R`, `results/exact.txt`, 16 runs of 200,000 draws): all ensembles of up to 2 or 3 trees on 4 records enumerated, each kind of move alone and all together, and with the sparse prior: total variation 0.002 to 0.005, mean z^2 0.79 to 1.54, P(M) within
1.6 SE. With a likelihood that tells nothing, M and the leaves per tree follow the prior.

**Not the paper's sampler in full.** Left out: births from the best single splits, the graft of a split into several leaves at once, the redraw of cut points, the grid of 100 cuts, at least 5 records per leaf, the intercept and M = 0. Its chains may mix better.

## 4. The study

`RULE-4.md` (fixed before), `study.R`, `results/study.txt`: new replicates of the same 46 problems; 3,864 fits and 5,520 of folds, none failed (one R-hat of M undefined, as M never moved). Log error ratio to 200 trees of the same burn-in, % (SE):

| arm | real | simulated | CPU to 200 trees (real) | y covered (real) | f covered |
|---|---|---|---|---|---|
| 50 trees | +5.9 (2.2) | -7.2 (2.4) | 0.25 | 0.954 | 0.978 |
| 100 trees | +2.3 (1.1) | -6.0 (1.1) | 0.49 | 0.950 | 0.983 |
| 200 trees | 0 | 0 | 1 | 0.947 | 0.987 |
| cross-validated, 50 or 200 | +0.2 (0.2) | -5.5 (2.4) | 4.56 | 0.948 | 0.987 |
| **sampled M** | **+6.7 (2.6)** | **-14.4 (4.7)** | 0.38 | 0.953 | 0.981 |
| sampled M, burn-in 1,000 | +4.4 (1.5) | -11.3 (5.9) | 0.34 | 0.949 | 0.975 |

| condition | sampled M | burn-in 1,000 |
|---|---|---|
| 1 as accurate as 200 trees: real / simulated | **no** / yes | **no** / yes |
| 2 better than every cheaper fixed size: real / simulated | **no** (50 trees) / yes | **no** (50 trees) / yes |
| 3 half the time of 200 trees | yes (0.38) | yes (0.35) |
| 4 coverage / interval scores | yes / **no** (y) | yes / **no** (y) |
| 5 at most 2 data sets lose 5% | **no** (5) | **no** (5) |

- Not a matter of a few data sets: the median loss to 200 trees is 1.1%, the 10% trimmed mean 2.6%, and 28 of 35 lose. Against 50 trees it is 0.9% (0.8) worse, better on 17 of 35.
- The simulated gains are mostly the two step functions (-42% and -48%, M about 6); without them it gains 8% (1.7). Few real data sets look like that: M is below 10 on two, and there it is 2.6% and 1.0% worse.
- **M does not mix.** R-hat 2.06 in the median and below 1.05 in 1 of 552 fits; 27 effective draws of 1,000. It must not be shown to a user as an estimate. Four times the burn-in does not help.

**Exploratory, after the verdict** (`long.R`, `results/long.txt`; 7 real data sets, 5 of them the losers, and Friedman; 15,000 iterations; starts with 34 and 200 trees): is it the chains or the model? Both.

- On 4 of the 8 the two starts still end far apart (M of 31 and 90, 52 and 129, 53 and 133, 125 and 160).
- Where they agree, on real data, M goes to the limit of 200: the model wants as many trees as it may have, so it saves no time in the end.
- Started with 200 trees it is as accurate as 200 trees (+0.9%, SE 1.3) at 0.92 of the time, started with 34 it is 4.3% (2.2) worse at 0.61.

## 5. Recommendation

Do not build it, and keep "Ensemble-structure changes" under "Not planned", now with this reason.

- **What it would take all the same**, estimated from this prototype and not measured: about a day of agent work for an engine with the remaining moves; 2 to 4 days for the layout of saved forests, prediction, the GPU kernel and a new version of the model file; 3 to 5 days for classification, sampled k, second forests and the 13 languages with their tests
  and documents. Risks: slow mixing of M, results that depend on the start, and files that older versions cannot read.
- **When to look again**: if somebody shows real data sets, not simulated functions, on which a learned M beats a fixed 200, or moves that bring R-hat of M below 1.05 in chains of ordinary length.
- **A question for the maintainer, outside this finding**: the default of 50 trees is 6% (SE 2) worse than 200 on these 35 real regression data sets, seen twice on separate splits, at a quarter of the time; on the simulated functions it is 7% better. 100 trees are between the two: -3.8% (1.3) on the real and +1.8% (1.6) on the simulated ones at
  twice the time of 50. Classification was not part of it. Changing a default needs a study with a rule of its own.

## Files and runs

`setup.R`, `fetch.R` (data), `RULE-*.md`, `sizes*.R` (run 53325328596), `exact_size_check.R` and `study*.R` (run 53330809690), `long*.R` (run 53333228924), `workflow-*.yml` (they ran from temporary branches, deleted since), `results/` (the `.rds` files hold every metric of every fit).
