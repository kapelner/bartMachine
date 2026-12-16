# Depth-decaying tree prior: implementation and study (ROADMAP item "Depth-decaying tree prior from the theory")

Base: commit 278636f. Everything lives here (.agent_work/depth_prior/); nothing else in the repo was touched.

## Files
- depth_prior.diff: the patch (diff -ruN base/bartMachine bartMachine, no jars or classes). scripts/apply_patch.py
  applies the same change to a fresh copy.
- calibration_draw_prior_tree.diff: optional `depth_decay` argument for the calibration scripts' `draw_prior_tree`
  (run_study.R, sbc_tables_vs_direct/sbc_driver.R), so a prior simulation can use the same split probability.
- LITERATURE.md: the priors in the four papers, with sources.
- scripts/: study.R (one task = one data set, every arm paired and saved at once, resumable), run_all.sh (4 R
  processes at most, load-gated at 16), analyze.R, analyze_shape.R, bitident.R, prior_check.R, wait_load.sh.
- results/: analysis.md (all tables), analysis_shape.md (decay shape at equal root probability), bit_identity.txt,
  prior_check.txt, test_tree_prior.txt, study_results.csv.xz (all 20,790 metric rows), raw_rds.tar.xz (per-arm files and logs).

## Implementation (off by default)
New arguments for `bartMachine()` / `build_bart_machine()`: `tree_prior = "cgm"` (or `"exponential"`) and
`depth_decay = 0.5` in (0, 1). With "exponential" a node at depth d splits with probability alpha * depth_decay^d, and
beta is not used. Jeong & Rockova's nu^(d+1) is alpha = depth_decay = nu. Every use of the split probability goes through it:
- bartMachine_b_hyperparams: new transient fields; setTreePrior(); probSplit(d); the depth term of the grow/prune
  prior log-ratio table (log p(d) + 2 log(1 - p(d+1)) - log(1 - p(d))). The grow ratio uses it and the prune ratio
  uses its negative. The change step has no prior ratio. The CGM branch is the old code, unchanged.
- bartMachine_d_init.GrowTreeFromPrior (dispersed starts): uses probSplit(depth).
- bartMachineRegressionMultThread: fields + setTreePrior(), passed to every chain (SetupBartModel) and to the
  permutation/CV builds (buildPermuteBartMachine).
- LenientDeserializer: the two new fields are allowed to default, so models saved by older versions still load.
- R: validation (assert_choice / assert_number), the Java call only when "exponential", stored in the model object,
  kept by the model duplicate (var selection and similar code; old models default to "cgm"), a line in the verbose
  build output and in summary(), roxygen + man/bartMachine.Rd. bartMachineCV / k_fold_cv pass them on through `...`.
- tests/testthat/test-tree-prior.R: 16 expectations, all passing. They cover validation, that the default is
  identical to explicit "cgm" with depth_decay ignored, that the option is recorded and reproducible, and a check
  that the grow/prune steps target the selected prior: at k = 1e5, P(depth 1 | not a stump) = (1 - p(1))^2.

Bit-identity when off (results/bit_identity.txt): baseline build vs patched build, fixed seeds. Six fits: default;
3 chains; 2 chains with dispersed starts; alpha 0.8 / beta 1.5 with dispersed starts; classification; 200 trees. For
each fit, identical() is TRUE on the in-sample fit, predictions, posterior draws, sigsqs, credible and prediction
intervals, variable counts, MH acceptance, tree depths and node counts.

Prior targeting (results/prior_check.txt). At k = 1e5 the posterior equals the prior. Given that the tree is not a
stump, the MCMC depth distributions match direct Galton-Watson draws for CGM and all three exponential settings
(e.g. P(depth 1 | not stump) 0.580 vs 0.580 and 0.832 vs 0.824).

Separate finding, which predates this work and affects every prior: stumps are under-sampled by a factor of 3.6 =
1/P(prune). A stump always proposes GROW, but the grow/prune transition ratios leave out the P(prune)/P(grow) factor.
CGM stump share: 1.5% vs 5.1% under the prior. This matches the MH-ratio bug reported in another session.

## Study design
Paired: each data set is fit by all 5 arms with the same seed. 200 trees (as in the calibration study), 250
burn-in, 1000 draws, 1 chain, 1 core. The simulation DGPs, seeds and classification construction come from
calibration/run_study.R. Test sets have n = 500.
Arms: cgm = 0.95 (1+d)^-2 (default); exp95_50 = 0.95 * 0.5^d (Rockova-Saha boundary 1/2); exp95_25 = 0.95 * 0.25^d
(equal to CGM at depths 0-1, faster decay after); exp30_30 = 0.3^(d+1) (Jeong & Rockova's own setting);
cgm30 = 0.3 (1+d)^-2 (their CGM comparator: same root probability as exp30_30, polynomial decay).
Cells:
- 20 replicates each: sim-friedman, sim-sparse, sim-highdim (p = 300) and sim-linear at n = 250 and 1000.
- 15 replicates each: sim-step and sim-heavytail at n = 250 and 1000; sim-friedman classification at n = 250 and 1000.
- 10 replicates each at 50 trees: sim-friedman and sim-sparse, n = 1000.
- 8 random 70/30 splits each of 8 regression and 2 classification datasets (the calibration study's bench-small set).
In total 350 data sets and 1750 fits, run in about 2.5 h with 4 processes. Power: with 20 replicates, the SE of a
paired RMSE ratio is 0.007-0.027 (typically 0.01), so effects of about 2-3% are detectable per cell; pooled over cells, about 1%.

## Results (paired ratio arm / cgm, mean (SE); full tables in results/analysis.md)
Out-of-sample RMSE of f, simulations, geometric mean over the 14 cells: exp95_50 1.098, exp95_25 1.008, exp30_30 0.909, cgm30 0.912.
| cell | exp95_50 | exp95_25 | exp30_30 | cgm30 | exp30_30 / cgm30 |
|---|---|---|---|---|---|
| friedman n=250 | 1.042 (.010) | 0.994 (.010) | 0.920 (.010) | 0.933 (.010) | 0.986 (.009) |
| sparse n=250 | 1.032 (.011) | 1.005 (.008) | 0.930 (.007) | 0.928 (.009) | 1.004 (.009) |
| highdim n=250 | 1.078 (.013) | 0.988 (.013) | 0.907 (.013) | 0.909 (.013) | 0.999 (.009) |
| linear n=250 | 1.152 (.011) | 1.008 (.008) | 0.842 (.009) | 0.839 (.009) | 1.004 (.005) |
| friedman n=1000 | 1.110 (.015) | 1.034 (.015) | 0.967 (.015) | 0.953 (.010) | 1.014 (.013) |
| sparse n=1000 | 1.112 (.019) | 0.987 (.016) | 0.857 (.013) | 0.857 (.015) | 1.001 (.011) |
| highdim n=1000 | 1.161 (.023) | 1.061 (.027) | 0.929 (.023) | 0.951 (.019) | 0.981 (.024) |
| linear n=1000 | 1.199 (.012) | 1.015 (.011) | 0.790 (.010) | 0.787 (.009) | 1.004 (.009) |
| step / heavytail (4 cells) | 1.05-1.18 | 0.99-1.00 | 0.81-0.93 | 0.82-0.94 | 0.99-1.01 |
| friedman / sparse n=1000, 50 trees | 1.046 / 1.058 | 1.023 / 0.991 | 1.053 / 1.015 | 1.062 / 1.032 | 0.994 / 0.985 |
| real regression (8 datasets, test RMSE) | 1.007 | 1.004 | 1.039 | 1.044 | 0.988 |
| real classification Brier (2) | 0.986 | 0.998 | 1.040 | 1.037 | |
| simulated classification Brier (2) | 0.998 | 1.000 | 1.004 | 1.006 | |
95% CI coverage of f (CGM averages 95.8%): exp95_50 +0.8 pp, exp95_25 -0.3, exp30_30 -2.9, cgm30 -3.3; worst cell
highdim n=1000, 91.8% under CGM vs 85.7% / 83.7%. Prediction-interval coverage: within 0.2 pp on average for every arm.
CI width: exp95_50 x1.18, exp95_25 x0.99, exp30_30 x0.78, cgm30 x0.77. Posterior sigma: the 0.3-root priors give
sigma closer to the truth (friedman n=250: 0.63 under CGM, 0.89-0.90 at alpha 0.3, truth 1). Mean leaves per tree:
CGM 2.5, exp95_50 3.3, exp95_25 2.5, exp30_30 / cgm30 1.7 (38-48% stumps). The fit-time ratios (0.54-0.86) are
biased in favour of the later arms, because cgm always ran first in each process (JVM warm-up) on a shared machine.
Read them as "not slower" only.

## Conclusion
No gain from the depth-decay shape. At equal root split probability, exponential vs polynomial decay is a wash:
exp30_30 / cgm30 RMSE ratio 0.998 over the simulations, 0.988 on real data, Brier 1.001, every cell within 2 SE of 1.
The same holds for exp95_25 / cgm (1.008). The decay the theory needs only changes the far tail (depth 4 and deeper),
which the posterior rarely reaches, so it does not matter in practice. Jeong & Rockova's simulations found the same.
The gamma = 1/2 boundary (exp95_50) is worse everywhere in the simulations (+10% RMSE, larger trees), because it splits
more readily than CGM at depths 1-5.

What does move results is the root split probability alpha, which bartMachine already exposes. At 200 trees, alpha = 0.3
lowers simulated RMSE by about 9% and gives a better sigma. It costs about 3 pp of CI coverage, is about 4% worse on the
real datasets, and is worse at 50 trees (the default). That is a tuning or default question for alpha and
num_trees (it fits the sigma^2 overconfidence item), not a reason for a new prior.

Recommendation (b): do not add the option. Mention the result in the documentation and close the roadmap item. The
patch is complete and bit-identical when off, and can be kept on file if the theory-matching prior is ever wanted
for its own sake.

## Draft texts
ROADMAP: remove the item. FINISHED.md:
- [x] Depth-decaying tree prior from the theory. Rockova & Saha (2019), Rockova & van der Pas (2020, Remark 4.3) and
      Jeong & Rockova (2023) prove near-minimax posterior concentration for a split probability that decays
      exponentially in depth (alpha^d, or nu^(d+1) with nu < 1/2). Linero & Yang (2018) keep CGM's form and use a
      prior on the number of trees instead. A paired study compared alpha * gamma^d (gamma 0.5 and 0.25 at alpha 0.95,
      and nu = 0.3) with CGM's alpha (1 + d)^-beta over 350 data sets: 12 simulation cells, 50 trees, and 10 real
      datasets. At equal root split probability the shape made no difference: RMSE ratio 0.998 (simulations) and
      0.988 (real data). The option was therefore not added. The decay only matters at depths the posterior rarely
      reaches. The root split probability does matter (alpha = 0.3: -9% simulated RMSE, +4% on real data, -3 pp CI
      coverage), and that is already the `alpha` argument.
Documentation (the `alpha` / `beta` entry in ?bartMachine, or the vignette):
  "The posterior-concentration theory for BART (Rockova and Saha, 2019; Jeong and Rockova, 2023) uses a split
  probability that decays exponentially in depth, alpha^d, instead of alpha (1 + d)^-beta. In our comparisons (with
  the same probability of splitting the root) the two gave the same predictions and intervals, so bartMachine keeps
  the Chipman et al. prior."
NEWS / CHANGELOG: nothing if the option is not added. If it is merged anyway:
  "* New `tree_prior = "exponential"` with `depth_decay`: a node at depth d splits with probability
    alpha * depth_decay^d (Rockova and Saha, 2019; Jeong and Rockova, 2023) instead of alpha (1 + d)^-beta. Off by
    default, and results are bit-identical when off. In a paired study it predicted no better than the default
    prior at the same root split probability."
