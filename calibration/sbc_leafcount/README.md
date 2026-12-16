# Leaf counts and the tree prior in the Metropolis-Hastings ratios (2026-12-16)

**Question.** The exact SBC (`../sbc_exact/`) left a small inverted U for f(x*) (edge share 0.1928, z = -4.5). The
grow step picks its leaf among the leaves with at least two records but its transition ratio counted all b leaves (and
prune counted b - 1), and the sampler's tree prior gave a leaf that cannot split the factor 1 - P_SPLIT(d) instead of 1.
Are the tree prior, the proposal counts and the reverse moves consistent, is the kernel in detailed balance with the
posterior, and does fixing it remove the residual?

**Answer: they were not consistent, and fixing them removes the residual.** Four things were wrong (derivation
below): the grow count (all leaves instead of the leaves the grow step can pick), the prune count (the same, for the
pruned tree), the prior's factor for leaves that cannot be split, and the missing P(PRUNE) / P(GROW), which is not 1
at a stump (GROW is forced there) or when `mh_prob_steps` has unequal grow and prune probabilities. With all four
fixed:

- **Direct check of stationarity** (`db_check.R`; one tree, 6 records, 2 predictors with two tied records, alpha 0.95,
  beta 0.5, priors fixed by the exact-prior hook; the posterior over the 36 partitions computed exactly by enumerating
  all 441 trees). Total variation distance between the sampler's partition frequencies and the exact posterior under
  the CGM prior:

  | | before | after |
  |---|---|---|
  | default `mh_prob_steps` (10 x 200,000 draws) | 0.183 (28 of 29 cells with abs(z) > 3) | 0.0045; rerun 20 x 200,000: 0.0037 (max abs(z) 2.3); pooled 30 runs: 0.0025 |
  | `mh_prob_steps` 0.4 : 0.2 : 0.4 | 0.203 | 0.0039 (max abs(z) 2.1) |
  | P(stump), exact 0.0226 | 0.0228 / 0.0050 | 0.0228 / 0.0225 |

  The unfixed sampler is also far from the posterior under the prior it was meant to target (every leaf 1 - P_SPLIT:
  TV 0.26 and 0.56),
  so before the fix the kernel was not in detailed balance with respect to either prior's posterior. The largest
  errors before were the 2-leaf trees: 3.65 times their posterior probability, the factor 1 / P(PRUNE) = 3.6 of the
  forced grow at a stump. The enumerated CGM prior masses sum to 1 (it is the law of the generative process); the
  "every leaf 1 - P_SPLIT" version sums to 0.247.

- **Exact SBC** (`sbc_driver.R`: ../sbc_exact's driver with the prior trees drawn from the generative CGM prior, no
  rejection step; the fixed sampler with the exact-prior hook; n = 250, 50 test points, 200 trees, 4 chains, 250
  burn-in, 1000 draws, 99 thinned draws, seeds 500000 + r, 1500 replicates, about 4 s per replicate on one core):

  | | unfixed (../sbc_exact) | fixed |
  |---|---|---|
  | edge share, ranks 0-9 or 90-99 (expect 0.200) | 0.1928, z = -4.5 | **0.1988, z = -0.7** |
  | 16 near-independent draws, edge share (expect 0.2353) | 0.2256, z = -5.7 | 0.2332, z = -1.2 |
  | last draw of each chain, edge share (expect 0.400) | 0.3959, z = -2.1 | 0.3982, z = -0.9 |
  | 20 bins, outermost (% of uniform) | 94, 96 | 98, 101 |
  | chi-square uniformity, 10 bins, p | 6.2e-7 | 0.35 |
  | f 95% interval coverage (cluster SE 0.0009) | 0.952 | 0.948 |
  | f 95% interval mean width | 0.329 | 0.324 |
  | true sigma^2 outside central 95% (SE 0.006) | 0.055 | 0.055 |

  Paired by replicate (same seeds): edge share +0.0060 (95% CI +0.0029 to +0.0091, p = 1e-4), interval width
  -0.0051, coverage -0.0041. On the 772 replicates whose data are identical in both runs (no prior tree was rejected
  in ../sbc_exact) the edge share rises by +0.0043 (CI +0.0014 to +0.0071). The inverted U is gone: the posterior
  draws were slightly too spread, consistent with the old kernel's excess of small trees grown from stumps and its
  wrong counts. By the number of prior trees with a one-record leaf (0-4, 5-7, 8-10, 11+): fixed 0.2005, 0.1979,
  0.1966, 0.2040 (slope +0.0005 per tree, p = 0.43); unfixed 0.1965, 0.1932, 0.1908, 0.1925. The residual deficit
  of the unfixed sampler is present at every level, as expected since its largest error (the stump factor) does not
  depend on one-record leaves. The coverage 0.948 (z = -2.4 against 0.95) is within what quantile intervals from
  1000 autocorrelated draws give; the rank statistics, which are the SBC criterion, are uniform.
  **The unfixed sampler on exactly the same data** (`sbc_leafcount_oldsampler.csv.xz`, the main tree's current Java with the hook, so
  also a check that the deficit is not an artefact of the older commit ../sbc_exact ran): edge share 0.1932 (z =
  -4.2), 16 draws z = -5.2, chi-square p = 0.002, coverage 0.951. Paired with the fixed sampler on identical data:
  edge share +0.0056 (95% CI +0.0037 to +0.0075, p = 1e-8), width -0.0040, coverage -0.0033; sigma^2 outside its
  interval 5.5% vs 5.1% (McNemar p = 0.46).

- **Accuracy** (`accuracy_check.R`, `accuracy_summary.R`; 10-fold CV with the calibration study's settings and fold
  seeds: 200 trees, 4 chains, dispersed starts, 250 burn-in, 1000 draws) on six of the study's datasets: RMSE after /
  before averages 0.991 (SE 0.015; r_boston 1.021, r_concretedata 0.972, r_ozone 1.003, r_wine_red 0.998, r_cpu
  0.957, r_baseballsalary 0.992), prediction-interval coverage 0.944 before and 0.946 after. No dataset gets worse
  beyond fold noise. Fit times are unchanged within the noise of the shared machine.

- **Test suite** (`run_tests.R`, NOT_CRAN = true, one core). On a copy of the main tree as of the start of this
  session with the Java fix: 236 tests, 1653 expectations, 0 failures. On a fresh copy of the main tree later in the
  session (the other agent's Tools.java and test changes in progress) with the whole patch: 242 tests, 1688
  expectations, 4 failures, all in `test-coverage-java.R` "Tools array arithmetic matches base R"
  (`binary_add_arrays`), which the other agent's `get_var_counts_over_chain(type = "trees")` fix changes and is
  unrelated to this patch; 1 skip (posterior < 1.8.0 installed). No test pins a seeded value that the fix changes, so
  no expected values needed updating; the new `test-mh-tree-proposals.R` passes with the fix and fails without it
  (total variation 0.17 for both settings).

**Recommendation:** ship in 1.4.5 (the maintainer decided so). The fix is local to `bartMachine_g_mh.java`, makes
the sampler target the posterior it documents, removes the SBC residual, and does not change accuracy. Seeded results
change for every model, which 1.4.5 already does (direct normal and chi-square draws).

## Derivation

Notation: P_SPLIT(d) = alpha (1 + d)^-beta; a leaf is *growable*, g(leaf) = 1, if it has at least two records and some
predictor has two distinct values among them (`isGrowableLeaf`, the checks the grow step and `GrowTreeFromPrior`
make), otherwise g = 0; P_RULE(eta) = 1 / (p_adj(eta) n_adj(eta)) (or the covariate prior's weight / n_adj), which
the grow and change proposals draw from; G(T) is the set of growable leaves of T, w_2(T) the number of singly
internal nodes (both daughters leaves); pi_G, pi_P, pi_C are `mh_prob_steps` (a stump always proposes GROW).

**Target.** The tree update is a Metropolis-Hastings step for P(T | R, sigma^2) proportional to P(R | T, sigma^2) P(T)
(leaf means integrated out). The tree prior of Chipman et al. (1998, 2010), and the law of the generative process "a
node at depth d splits with probability P_SPLIT(d) if it can be split, its rule from P_RULE", is

    P(T) = prod_{internal eta} P_SPLIT(d_eta) P_RULE(eta)  x  prod_{leaves l} (1 - P_SPLIT(d_l))^g(l).

A leaf that cannot be split has the factor 1: it splits with probability 0. This is normalised (it is the law of the
process): on the tiny problem of `db_check.R` the enumerated prior masses sum to 1. The version the sampler used,
with the factor 1 - P_SPLIT(d) for every leaf (also in the paper, A.1, "Tree structure ratio"), sums to 0.247 there:
it is the generative prior times prod over unsplittable leaves of (1 - P_SPLIT(d)), a different prior that
penalises unsplittable leaves (and is not what `GrowTreeFromPrior` or the dispersed starts draw from). BayesTree
gives such leaves the factor 1 (its `pgrow` returns 0 for a node that cannot split).

**Grow T -> T\* at leaf eta (growable), rule rho; the reverse is prune of eta in T\*.**

    q(T -> T*) = pi_G(T) (1 / |G(T)|) P_RULE(eta),      pi_G(T) = 1 if T is a stump, else pi_G
    q(T* -> T) = pi_P (1 / w_2(T*))
    P(T*) / P(T) = P_SPLIT(d) P_RULE(eta) (1 - P_SPLIT(d + 1))^(g(eta_L) + g(eta_R)) / (1 - P_SPLIT(d))

(eta was growable, so it loses the factor 1 - P_SPLIT(d)). Hence

    r_grow = [pi_P / pi_G(T)] |G(T)| / w_2(T*)  x  P_SPLIT(d) (1 - P_SPLIT(d+1))^(g_L + g_R) / (1 - P_SPLIT(d))  x  LR

with P_RULE cancelling between the transition and the prior ratios (the code keeps both `p_adj n_adj` terms, which
cancel exactly, as the paper's formulas do).

**Prune T -> T^- at singly internal eta.** The reverse grow picks eta among G(T^-), and
|G(T^-)| = |G(T)| - g(eta_L) - g(eta_R) + 1 (eta becomes a leaf and is growable: it has a valid rule, both
daughters non-empty, and its rule's predictor was in its candidate list); pi_G(T^-) = 1 if eta is the root. So
r_prune = 1 / r_grow(T^- -> T) evaluated with these counts:

    r_prune = [pi_G(T^-) / pi_P] w_2(T) / |G(T^-)|  x  (1 - P_SPLIT(d)) / (P_SPLIT(d) (1 - P_SPLIT(d+1))^(g_L + g_R))  /  LR

**Change at singly internal eta** (w_2 unchanged, the new rule rho\* from P_RULE): the transition ratio is
P_RULE(rho) / P_RULE(rho\*) and the prior ratio P_RULE(rho\*) / P_RULE(rho) times the daughters' leaf factors, which
change when the new rule changes whether a daughter is growable:

    r_change = (1 - P_SPLIT(d + 1))^((g(eta*_L) + g(eta*_R)) - (g(eta_L) + g(eta_R)))  x  LR.

With the old prior (every leaf 1 - P_SPLIT) this factor is 1, which is why the paper (A.3) and the code had only LR.

Each pair of moves is mutually reverse with r(T -> T\*) = 1 / r(T\* -> T), so min(1, r) gives detailed balance with
respect to the posterior. A proposal that fails (a rule with an empty daughter, no growable leaf, a split value that
cannot be drawn) is a proposal to stay put and does not disturb this.

**What was inconsistent before.**

1. Grow counted b = all leaves, but picked uniformly among the leaves with at least two records (and rejected a
   picked leaf with no predictor that can split). The probability of a given grow is 1 / (number of leaves it can
   pick), so the ratio was too large by b / (that number) whenever a tree had a one-record leaf. This is wrong under
   either prior.
2. Prune used b - 1 = all leaves of the pruned tree for the reverse grow: the same error in the other direction.
3. The prior's leaf factor 1 - P_SPLIT(d) for unsplittable leaves (the target was not the CGM prior).
4. The factor P(PRUNE) / P(GROW) of the paper's A.1 and A.2 was dropped from the code (it is 1 when the two
   `mh_prob_steps` are equal, the default), but at a stump GROW is forced, so the true factor is pi_P / 1 for a grow
   from a stump and 1 / pi_P for a prune to a stump: growing a stump was over-accepted by 1 / pi_P = 3.6 at the
   default, and with unequal `mh_prob_steps` every grow and prune ratio was off by pi_G / pi_P. The paper's formula has
   P(GROW) but does not say that at a stump it is 1 ("prune steps are not considered in trees that consist of a
   single root node").

The change step needed no fix of its counts (w_2 and P_RULE cancel); it needs the daughters' leaf factor once the prior
is fixed (3).

**Relation to the paper (Kapelner & Bleich 2016, Appendix A).** The fix keeps the paper's ratios with three
changes: b is the number of growable leaves (|G(T)|; in A.2 b - 1 becomes |G(T^-)|), P(PRUNE) / P(GROW) is kept
and P(GROW) = 1 at a stump, and in the tree structure ratios a leaf that cannot be grown has 1 - P_SPLIT replaced by
1 (A.1: the factor (1 - alpha / (2 + d)^beta)^2 becomes (1 - alpha / (2 + d)^beta)^(g_L + g_R); A.2 its inverse;
A.3: the factor above instead of 1). For data where every leaf with at least two records can be split (continuous
predictors) and the default `mh_prob_steps`, the only differences are at one-record leaves and at stumps.

## The fix

`leafcount_fix.diff` (against the main tree's files as of this session; it has since been applied to the main tree,
and `git apply -R --check leafcount_fix.diff` passes there). The Java part:

- `doMHGrowAndCalcLnR`: picks the leaf uniformly among `growableLeaves(T)` (replaces `pickGrowNode`, removed), b =
  their number, and adds log(pi_P / pi_G(T)) with pi_G(T) = 1 for a stump.
- `calcLnTreeStructureRatioGrow(node, num_growable_daughters)`: subtracts (2 - g_L - g_R) log(1 - P_SPLIT(d + 1))
  from the old table value. `numGrowableDaughters` gives a deferred proposal daughter with at least two records its
  index array first (its candidate predictors depend on its records), the only extra work per proposal.
- `doMHPruneAndCalcLnR` / `calcLnTransRatioPrune`: |G(T^-)| = |G(T)| - g_L - g_R + 1 instead of b - 1, and
  log(pi_G(T^-) / pi_P) with pi_G(T^-) = 1 when the root is pruned.
- `doMHChangeAndCalcLnR`: adds ((g\*_L + g\*_R) - (g_L + g_R)) log(1 - P_SPLIT(d + 1)).
- New helpers `isGrowableLeaf`, `growableLeaves`, `numGrowableDaughters`, `lnOneMinusProbSplit`, and
  `everyLeafWithTwoRecordsIsGrowable`: when some predictor has n distinct values and there are no interaction
  constraints (typical with a continuous predictor), every leaf with two or more records can be grown, so no
  predictor list is tabulated and no deferred daughter is materialized; seeded results are bit-identical with and
  without this shortcut (checked with plain, interaction-constrained and all-tied-predictor models). A javadoc link
  in `bartMachine_d_init.java` updated, and the javadocs of the grow, prune and change steps give the corrected
  formulas and how they differ from the paper's.
- The release parts of the patch: the vignette's appendix A (grow and prune transition ratios with |G(T)| and
  P(GROW) = 1 at a stump, the tree prior with exponents g, the closed form only when both daughters are growable, the
  change step's extra factor, a remark on versions before 1.4.5) and a bullet in "Changes since the original
  publication"; a NEWS.md entry ("Results for a fixed seed change"); the regression test
  `tests/testthat/test-mh-tree-proposals.R` (the enumerable one-tree problem with the package's own data-derived
  priors; seeded total variation 0.025 and 0.057 with the fix, 0.17 and 0.17 without, threshold 0.1; 17 s).

Known limit: with missing data a predictor can pass the "two distinct values" check (NaN != NaN) with no split value
(n_adj = 0); such a leaf counts as growable and a grow there is a failed proposal. This is consistent (the prior and
the proposal use the same P_RULE), but strictly the CGM prior would treat it as unsplittable. Unchanged from before.

## Files

- `leafcount_fix.diff`: the release change (Java fix and comments, vignette appendix and "Changes since the original
  publication", NEWS.md, the new test `tests/testthat/test-mh-tree-proposals.R`), without the jar (rebuild with
  `ant dist`). Already applied to the main tree. `make_patch.sh` regenerates such a patch against a moving main tree
  by a 3-way merge (it refuses once the new test file exists there).
- `db_check.R`, `db/`: the direct stationarity check (`Rscript db_check.R <lib> <label> <out_prefix> [R] [iters]
  [default|unequal] [seed0]`) and its results for the unfixed (`before`) and fixed (`after`) samplers.
- `sbc_driver.R`, `run_sbc.sh` (`bash run_sbc.sh <lib> 1 1500 3` from the directory that gets `work/`; resumable),
  `merge.R`, `analyze.R`, `analysis.txt`: the exact SBC. `sbc_leafcount.csv.xz`: the fixed sampler (75,000 rows);
  `sbc_leafcount_oldsampler.csv.xz`: the unfixed sampler on exactly the same data (run from a subdirectory with the
  unfixed library, merged with `merge.R` and renamed). The work directories were removed after merging.
- `accuracy_check.R`, `accuracy_summary.R`, `accuracy/`: the accuracy check.
- `run_tests.R`, `tests/`: the testthat runs.

Libraries used: the unfixed sampler is the main tree's Java as of this session plus `../sbc_exact/exact_prior_hook.diff`;
the fixed one is the same plus the Java part of `leafcount_fix.diff`. The hook is debug-only and not in the patch.

## The split point grid (`num_cuts`, 1.4.5)

`db_check_grid.R` is `db_check.R` with an extra argument `num_cuts` (0 = off): the exact enumeration gives a split on
predictor j at node S the prior P_SPLIT / (number of splittable predictors) / |C(S, j)| per candidate, where C(S, j)
is the set of grid cuts c with min <= c < max of the node's values, or the distinct values less the max if none (the
sampler's rule, same arithmetic). Run with the debug exact-prior hook library as above. Results (`db/grid*.txt`, TV to
the exact posterior under the grid prior; 10 x 200,000 draws unless noted): num_cuts 3, default `mh_prob_steps` 0.0066
(0 of 24 cells abs(z) > 3); num_cuts 3, 0.4 : 0.2 : 0.4 0.0075 (3 of 24), rerun 20 runs seeds 2001+ 0.0039 (0 of 24,
max abs(z) 2.6); num_cuts 10 0.0050 (1 of 28). The grid posteriors are at TV 0.11-0.13 from the distinct-value
posterior, so the check separates the two priors. With num_cuts = 0 the same script reproduces `db/db_after_default.txt`
exactly.

