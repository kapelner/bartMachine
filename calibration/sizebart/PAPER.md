# SizeBART as the paper describes it, and how it would fit this engine

Source: arXiv 2612.32372 (19 December 2026), text and supplement, read from the LaTeX source on 2027-01-02. The authors' code (GPL) was not opened.

## The model

f(x) = mu0 + the sum of M trees, M between 0 and M_max = 200. M has a beta-binomial prior: each of the M_max trees is active with probability theta, theta ~ Beta(1, 5). Mean 33 trees, 90% between 2 and 91.
Given M it is BART with M trees: the leaf values have the variance sigma_mu^2 / M, so that f has the same prior variance at any M. New beside M: an intercept mu0 (an ensemble of 0 trees is allowed), and at least 5 records per leaf on at most 100 cut points.

## The sampler

Inactive trees and theta are integrated out, so only active trees cost time. An iteration is the usual sweep (grow, prune, change, redraw of a cut point), and then moves of M:

| move | what it does |
|---|---|
| birth, death (10 per iteration) | adds a tree drawn half from the prior and half from the single splits by their marginal likelihood; removes a random one |
| partner (10) | the same, with the leaf values of one other tree integrated out and redrawn jointly (a linear system of the size of both trees) |
| graft, ungraft (half of the partner moves) | takes a split out of a tree and makes it a tree of its own, and back |
| stump beside the tree in turn (1 per tree) | the partner move for a tree without splits: needs only the sums of the leaves, O(leaves) |

Each ratio has the factor of all the other trees' leaf values, whose prior variance changes from sigma_mu^2 / M to sigma_mu^2 / (M + 1). M is held at 34 for the first half of the burn-in.
The minimum leaf size makes the tree prior's constant unknown, which matters once M changes; an auxiliary count per tree removes it.

## Proven, and not

- **Proven** (supplement, checked by reading only): every move leaves the posterior unchanged, the chain converges from any start, and the log score is at most log(1 / prior of k) worse than that of the same model with k trees (4.8 in total for k = 50).
- **Not proven, and said so**: nothing on RMSE, nothing on how fast M mixes. M itself has no meaning as "the number of trees of the truth", since a tree can be split into two that fit the same.
- **Mixing, by their own study 4** (Friedman, n = 1,500, 6,000 iterations): R-hat of M 1.11 in the median and above 1.05 in 18 of 20 data sets; 1.04 with 5 times and 1.01 with 20 times the length. bartMachine's default is 1,250 iterations.

## What the numbers of the paper say about 50 trees

The abstract compares with the package dbarts: better than 50 trees in 17 of 18 simulated settings. Their supplement also has their own sampler with the number of trees fixed (Tables "Test RMSE" and "Single-core seconds"), which is the comparison
that isolates learning M. Geometric means over the 18 settings, computed here from the tables (SE over settings):

| SizeBART against | RMSE ratio | better in | time ratio (range) |
|---|---|---|---|
| dbarts, 50 trees | 0.924 (0.019) | 17 of 18 | 0.67 (0.37 to 1.32) |
| dbarts, 200 trees | 0.870 (0.034) | 18 of 18 | 0.16 (0.08 to 0.34) |
| **the same sampler, 50 trees** | **0.971 (0.019)** | **8 of 18** | **1.07 (0.52 to 3.10)** |
| the same sampler, 200 trees | 0.898 (0.036) | 13 of 18 | 0.31 (0.16 to 0.82) |
| the same sampler, size by cross-validation | 1.014 (0.010) | 3 of 18 | 0.02 (0.01 to 0.07) |

So most of the gain over "BART with 50 trees" is that of their sampler over dbarts, not of learning M. The real data of the paper are two sets: a weak signal (n = 424: 0.665 against 0.669) and California housing (0.235 against 0.239).

## How it would fit here

| part of bartMachine | fit |
|---|---|
| tree prior | easier than in the paper: a node that cannot be split is a leaf with probability 1, and there is no minimum leaf size, so the prior sums to 1 and the auxiliary counts are not needed |
| intercept | not needed if M >= 1 (y is centred on the middle of its range, as today); M = 0 would need it |
| leaf variance | sigma_mu^2 / M; the chain holds it as one number, to be reset when M changes |
| sampled k | its full conditional needs the sum over the leaves of M * mu^2; straightforward, but k and M then both move the same scale, and would mix slower |
| sparse prior (the default) | a birth must draw its split variables by the current split probabilities, and the count of failed picks must leave with a dead tree; the single-split proposal and the graft need the prior of every rule |
| warm start | sets all trees of a fixed number: M must be held until it ends |
| second forests (heteroskedastic, causal), log-linear, multiclass, ordinal | one M per forest; variance and rate leaves are not Gaussian, so no partner or graft move in closed form |
| classification | the moves work on the latent variables; level and scale moves use the number of trees |
| saved forests, prediction, model file | draw g and tree m are at g * num_trees + m everywhere (flat arrays, the merging of equal trees of neighbouring draws, the model file, the GPU kernel). Either pad every draw to M_max with empty trees (prediction and storage as with 200 trees), or a new layout with an offset per draw and a new version of the file |
| 13 languages | the C interface's settings, the accessors that return draws by tree, the MH acceptance plots and `num_trees` in the summaries, in all 13 |
