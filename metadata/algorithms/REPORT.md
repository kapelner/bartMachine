# Algorithm report

What algorithms bartMachine uses, and where the literature or other software may have faster ones. Written by `.github/scripts/algorithm_audit_run.py report`; the workflow `algorithm-audit-drift` keeps it current by pull requests. Do not edit it by hand: decisions go into `research_triage.csv` (see [README.md](README.md)).

The findings come from research agents that read papers and documentation. **The claimed gains are the sources', not measurements of bartMachine**: benchmark before adopting one.

## Problems

| Problem | Methods in use | Last researched | Findings | Without a decision |
|---|---|---|---|---|
| [Evaluating many small trees on many rows](#forest-prediction) | Block evaluation with masks, One tree per run of equal trees, Block evaluation with ranked splits, Walking the tree | 2026-12-17 | 3 | 0 |
| [Counts and weights from the kept trees](#forest-summaries) | Pairs of predictors on a path, Weights from shared leaves, Split counts per predictor | 2026-12-17 | 2 | 0 |
| [Choosing hyperparameters by refitting](#hyperparameter-tuning) | Grid search with cross-validation, Random search, successive halving and Bayesian optimization | 2026-12-17 | 3 | 0 |
| [Residual variance of a linear regression](#least-squares-variance) | Householder QR, column by column | 2026-12-17 | 5 | 0 |
| [Convergence diagnostics of chains](#mcmc-diagnostics) | Geweke's z with an autoregressive spectrum, Effective sample size by Geyer's sequences, Rank-normalized split R-hat | 2026-12-17 | 3 | 0 |
| [Residuals, partitions and sums of a node](#node-statistics) | Partition without branches, Running sum of fits, Sums through lists of records | 2026-12-17 | 5 | 0 |
| [Parallel chains and refits](#parallel-scheduling) | Dynamic queue of jobs on threads | 2026-12-17 | 2 | 0 |
| [Partial dependence of tree ensembles](#partial-dependence) | Partial dependence by repeated prediction, Partial dependence in one pass per tree | 2026-12-17 | 1 | 0 |
| [Variable selection and tests with a permutation null](#permutation-selection) | Permutation null of inclusion proportions, Permutation tests of fit, Cutoffs from the null distribution | 2026-12-17 | 4 | 0 |
| [Quantiles of posterior and predictive draws](#posterior-intervals) | Quantile of a normal mixture by root finding, Quantiles of simulated predictions, Quantiles by selection | 2026-12-17 | 3 | 0 |
| [Uniform, normal and gamma random numbers](#random-numbers) | Fisher-Yates shuffle, Marsaglia-Tsang gamma draws, xoshiro256++, Ziggurat normals | 2026-12-17 | 3 | 0 |
| [Normal and chi-squared distribution functions](#special-functions) | Chi-squared quantile by Newton's method, Cody's normal distribution function, Rational normal quantile with Halley steps | 2026-12-17 | 3 | 0 |
| [Candidate split rules of a node](#split-candidates) | Distinct values with a mark array, Rank coding of predictors, Cached lists of usable predictors, Uniform grid of cuts | 2026-12-17 | 6 | 0 |
| [Posterior sampling for sums of trees](#tree-ensemble-mcmc) | Bayesian backfitting, Grow-from-root warm start, Gibbs step for the leaf variance, Grow, prune and change proposals, Starting trees from the prior, Gibbs step for the sparse Dirichlet split prior | 2026-12-17 | 5 | 0 |
| [One-sided truncated normal draws](#truncated-normal) | Rejection sampling of a truncated normal | 2026-12-17 | 3 | 0 |

## Findings by problem

<a id="forest-prediction"></a>

### Evaluating many small trees on many rows

#### Reuse labels across consecutive draws. When the Metropolis-Hastings proposal for tree m is rejected, kept draws g-1 and g have the same splits and differ only in leaf values. Compare each tree's splits with those of tree m in the previous draw once, in rank_splits; in evaluate keep the 64 two-byte labels of each of the num_trees trees (6.4 KB per thread for 50 trees) and, for an unchanged tree, skip label_records and call only add_fit with the new leaf values. The mask path can keep labels in the same way. `forest-prediction#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `ranked-block-evaluation`, `mask-block-evaluation`
- **Now:** Every tree of every kept draw is evaluated from scratch: all its splits relabel the block, then its leaf values are added. Nothing is carried from draw g-1 to draw g.
- **Claimed gain:** Not quantified by any source for prediction. The repository's own calibration/depth_prior/results/analysis.md gives acceptance rates after burn-in of 0.12-0.65 at the default prior, so about 35-88% of consecutive trees are unchanged with thin = 1. Only the labelling part is saved, not the leaf addition, so the total gain is bounded by that part's share of the time (not measured). For fitting, a cached leaf index per row was reported as the largest single gain at its stage in a BART implementation (no figure given).
- **Trade-offs:** Same leaf values added in the same order, so results should stay bit-identical for every thread count and instruction set. The gain shrinks with thin > 1 and with high acceptance rates, and is lost at chain boundaries. Needs a per-thread label buffer (25.6 KB at 200 trees, close to the size of an L1 cache) and a comparison pass over the nodes. The idea is inferred from leaf-index caching in BART samplers; the searches found no paper or package that applies it to prediction from saved draws.
- **Suggested action:** Prototype in ForestEvaluator. First profile the share of label_records versus add_fit, then time with scripts/benchmark_versions.R at 50 and 200 trees on data with low and high acceptance, under the keep rule in FINISHED.md.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://arxiv.org/html/2410.23244v2 https://andrewherren.github.io/posts/2026-04-23-bart-laptop/

#### Use a branch-free binary search with a fixed number of steps (conditional moves), run over the 64 rows of a block together so that it can be vectorized; for predictors with few distinct split values, count the split values below x with vector compares, as CatBoost's binarization stage does. Also write the second (missing-right) column only for predictors that some split uses with missing_right. `forest-prediction#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `ranked-block-evaluation`
- **Now:** ForestEvaluator::encode (called by evaluate) turns every value of every used predictor into a rank with std::lower_bound, one row at a time. This costs O(p log splits) per row with hard-to-predict branches, and it writes two code columns per predictor even when no missing values occur.
- **Claimed gain:** Algorithmica reports 2.5-3x over std::lower_bound on small arrays (Clang 10, Zen 2). AVX in place of SSE gave 35% on the binarization stage of MatrixNet, CatBoost's predecessor. Both figures are for the encoding stage only. Its share of bartMachine's prediction time is not measured; it grows with the number of predictors used and shrinks with the number of kept trees.
- **Trade-offs:** The codes are integers and must be identical, so predictions stay bit-identical. Probably negligible at p = 10 and possibly a large share at p in the hundreds or thousands. Compilers do not always emit conditional moves, so check GCC, clang and Windows builds. Khuong and Morin find sorted order with a good binary search best for small arrays, so an Eytzinger layout is not needed.
- **Suggested action:** Profile encode() against add_ranked_tree for n = 5,000 at p = 10, 100 and 1000 (r_treemodel_high_p). If encode takes more than about 10% of the time, replace the search and time it.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://en.algorithmica.org/hpc/data-structures/binary-search/ https://doi.org/10.1145/3053370 https://arxiv.org/abs/1509.05053 https://doi.org/10.48550/arXiv.2205.07307 https://arxiv.org/abs/2205.07307

#### For regression, where the response is linear in the tree sum, collapse trees with the same splits into one tree whose leaf values are the sums, at least for runs of unchanged trees in consecutive draws, and evaluate each distinct tree once. This saves the leaf addition as well as the labelling. Classification cannot use it, because the probit transform is applied per draw. `forest-prediction#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `ranked-block-evaluation`, `mask-block-evaluation`
- **Now:** When only the posterior mean is wanted (draws == nullptr: cross-validation's posterior_mean, average_prediction over several models, and predict when the draws are too many to cache), regression still evaluates every tree of every draw.
- **Claimed gain:** Not quantified by any source. Evaluations would fall to about the share of trees that changed: 0.12-0.65 of them at the acceptance rates in calibration/depth_prior/results/analysis.md. RapidScorer merges equal split nodes across trees, a related but weaker form of sharing.
- **Trade-offs:** Same posterior mean, but a different order of summation, so it agrees within rounding error and not to the last bit. It would break the stated exact agreement between bart_posterior_mean_cpp and bart_draws_mean_cpp (the comment in rcpp_bart.cpp). It stays deterministic across threads and instruction sets if the merging is done once, before the parallel part. Only the mean-only regression paths gain. The merge is inferred from the code and the acceptance rates; no source found does it for MCMC draws.
- **Suggested action:** Consider only after the label-reuse finding is measured. Decide first whether the bit-for-bit agreement of the cached and uncached means must hold; if so, drop this.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: low
- **Sources:** https://api.crossref.org/works/10.1145/3219819.3219857 https://doi.org/10.1145/3219819.3219857 https://ar5iv.labs.arxiv.org/html/2305.08579 https://arxiv.org/html/2410.23244v2

- `tree-walk`: unclear. Used for 1-4 rows and for trees of 64 or more nodes. Cache layouts (van Emde Boas, forest packing) target deep trees; kept trees have 2-8 leaves stored contiguously, so they offer little. Compiled trees (lleaves, treelite) need a compiler at run time, which is unsuitable for CRAN. One blog post found branchless traversal slower on CPU when fitting BART. Reusing the leaf of an unchanged tree could help here too, but only if 'same as the previous draw' flags are stored with the model, because comparing the trees per call costs about as much as walking them; no source quantifies this.

<a id="forest-summaries"></a>

### Counts and weights from the kept trees

#### Run-length deduplication of kept trees: for each tree position m, compare split_attribute, split values, left_child and missing_right of draw g+1 with draw g in the same chain (leaf values are ignored, as the weights do not use them). Process each run once and add multiplicity x weight. Trees without a split need no row walks: add their constant 1/(n x trees) once for all at the end. `forest-summaries#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `leaf-cooccurrence-weights`
- **Now:** For every kept tree, all training and new rows are walked to their leaves, then 1/(leaf size x trees) is added for every pair in the same leaf: O(kept trees x (n + n_star + pairs)). With about 2.5 leaves per tree the pairs are a large share of n x n_star. Nothing is reused when tree m of draw g+1 has the same splits as tree m of draw g.
- **Claimed gain:** No source benchmarks this; it is my derivation. With thin = 1 (the default) a tree's structure changes only when its proposal is accepted, so the work falls at most by a factor of about 1/(acceptance rate). calibration/depth_prior/results/analysis.md reports acceptance of 0.12-0.65 under the CGM prior, which gives about 1.5x to 8x, commonly 2x to 4x. Inglis et al. also observe runs of identical trees in bartMachine and about 35% acceptance in dbarts.
- **Trade-offs:** Same weights up to rounding in the last bits, since c x w replaces c additions; still deterministic for a seed. Comparing trees costs O(nodes), far below one row walk. The gain shrinks with thin > 1 or high acceptance. This is a diagnostic function, not the sampler, so the priority is moderate.
- **Suggested action:** Add the run check to projection_weights and time it at n = n_star = 500-2000 with 50 and 200 trees and 1000 draws; compare with the present result within 1e-12. bart_same_leaf_cpp (rcpp_bart.cpp) could copy a run's result in the same way.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://doi.org/10.52933/jdssv.v4i1.79 https://ar5iv.labs.arxiv.org/html/2208.08966 https://arxiv.org/abs/2208.08966

#### For a batch of trees, find all leaves in parallel by tree, then accumulate in parallel over blocks of training records, each block taking all trees of the batch in order. Every column of the result belongs to one training record and so is written by one thread, with no atomic updates or reductions, and a block of columns stays in cache across trees. `forest-summaries#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `leaf-cooccurrence-weights`
- **Now:** One thread. Each tree sweeps the whole n_star x n matrix of doubles, so once the matrix exceeds the cache every tree reads and writes it from memory again. The other row-wise summaries in the same file already use parallel_blocks.
- **Claimed gain:** Not quantified for this layout. The RFX paper claims near-linear scaling on 16-64 cores for OpenMP CPU proximities, without showing a measurement. grf threads its leaf lookup by tree but accumulates serially. MAGNUS supports cache-sized chunks for multithreaded sparse products, with no figure that transfers to this dense case.
- **Trade-offs:** Bit-identical for any number of threads, and to the present result, because each cell still adds its terms in tree order (unlike RFX's thread-local buffers, whose reduction order can change the rounding). Needs a buffer of leaf numbers of batch x (n + n_star), and the number of cores passed to the C++ function. Small problems gain little.
- **Suggested action:** Do this after the deduplication, with the existing parallel_blocks and the package's core setting. Do not adopt the sparse product QW' (arXiv:2601.02735): its cost also grows with the same-leaf pairs, its authors report degraded scaling for shallow trees, and the weights here are nearly dense.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://arxiv.org/html/2511.19493v1 https://raw.githubusercontent.com/grf-labs/grf/master/core/src/prediction/collector/TreeTraverser.cpp https://raw.githubusercontent.com/grf-labs/grf/master/r-package/grf/bindings/AnalysisToolsBindings.cpp https://arxiv.org/abs/2501.07056

- `interaction-pair-counts`: no faster acceptable found. Trivial: about 2.5 leaves per tree, so a tree has at most a few pairs and a linear search of the list is as good as any set. The summary over replicates is O(p^2 x models), the size of its input. Path-interaction papers found (JigSaw, TreeSHAP-IQ, WOODELF++) compute other quantities.
- `split-counts`: no faster acceptable found. Trivial: one pass over the nodes, O(nodes); nothing faster.

<a id="hyperparameter-tuning"></a>

### Choosing hyperparameters by refitting

#### Fit each (k, number of trees, alpha, fold) once, at one base pair, and get the other (nu, q) pairs by importance reweighting of the kept draws. In bart_chain.cpp, nu and lambda are used only in setup() and sample_sigsq(), so the posteriors differ only by the prior of sigma^2. With v = sigma^2 and c = nu * lambda, the weight of a draw is proportional to v^(-(nu2 - nu1)/2) * exp(-(c2 - c1)/(2v)): one number per draw, from sigsqs_. With (3, 0.99) as base, which has the smallest nu and c of the three default pairs, the weights are bounded for the other two, so their variance is finite. The out-of-fold prediction becomes a weighted mean over draws. Compute the effective sample size of the weights and refit when it is low. `hyperparameter-tuning#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `grid-search-cv`
- **Now:** cross_validate runs a separate chain for every (nu, q) pair: with the default regression grid, 3 pairs x 3 k x 2 numbers of trees x 5 folds = 90 fits.
- **Claimed gain:** Up to 3x fewer CV fits for the default regression grid (90 to 30), from counting fits, not measured. No source does this for BART. In other models, one fit plus reweighting took 1.0 against 201.9 minutes for 91 refits, and 8.6 against 295.6 minutes for 54 refits (Ohigashi and Sugasawa 2025).
- **Trade-offs:** Regression only: classification has no (nu, q) grid. The target is the same posterior mean for each grid point, but the numbers are not those of separate chains, so the chosen point can change; hence keeps_estimator = no by the audit's rule. It stays reproducible from the seed for any number of threads. Monte Carlo error grows as the effective sample size falls; the weights should be worst where the least-squares variance is much larger than sigma^2 (strong nonlinear signal, little noise), so a fallback to a refit is needed. Finite variance does not by itself mean a useful effective sample size. The pairs would share draws, which should remove Monte Carlo noise from their comparison; calibration/cv_grid_study found two splits agree on (nu, q) in only 22% of the cases. Needs predictions per draw (or a weighted accumulation) in the fold's use step.
- **Suggested action:** Add to the ROADMAP 2.2.0 item 'Smarter hyperparameter search for bartMachineCV'. First a check without engine changes: on the problems of calibration/cv_grid_study, fit at (3, 0.99), reweight to (3, 0.9) and (10, 0.75), and compare the effective sample size and the out-of-fold RMSE with separate fits under several seeds. Adopt only if the differences are within the seed-to-seed noise.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: no; confidence: medium
- **Sources:** https://doi.org/10.48550/arXiv.2510.10034 https://arxiv.org/abs/2510.10034 https://arxiv.org/html/2510.10034 https://doi.org/10.1214/11-AOS913 https://arxiv.org/abs/1202.5160 https://arxiv.org/abs/2107.14054

#### Stop points between folds, in two strengths. (a) Lossless: the pooled squared error, Brier score, log loss and number misclassified are sums of non-negative terms, so a point whose sum over the folds done exceeds the full total of a finished point cannot win and can be dropped; the chosen point is identical. (b) Heuristic: the 'forgiving' rule of Bergman, Purucker and Hutter, which drops a point when its mean over folds is worse than the best point's worst fold, or a test on paired fold errors (racing, Wilcoxon). The builds are already ordered fold by fold with the same seed for all points of a fold, which suits paired comparisons. `hyperparameter-tuning#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `grid-search-cv`
- **Now:** Every grid point is fitted on every fold, also when its error on the first folds already shows that it cannot win.
- **Claimed gain:** Not quantified for BART or for grids of this size. Bergman et al. (random search, MLP and random forest): model selection converges faster in about 94% of datasets, by about 214% on average. Krueger et al.: up to 120x with sequential tests on growing subsets of the data. The lossless rule should save little on the regression grid, where points differ by a few percent, and more where a point is far worse.
- **Trade-offs:** (a) keeps the winner exactly but leaves dropped points without a full error in cv_stats. (b) can change the winner: the 'aggressive' rule of the same paper missed the best result on 18 to 21 of 36 datasets for the MLP, the forgiving one on 0 to 6. With 5 folds, statistical tests have little power. Today all folds and points run in one parallel queue; stopping needs a barrier between folds so that the result does not depend on the number of threads, which loses some parallel efficiency when there are more cores than points. Interacts with the noise of the out-of-fold error, which the grid study names as the limit.
- **Suggested action:** Extend the ROADMAP 2.2.0 successive halving item, which mentions only 'perhaps fewer folds', with stopping between folds. Replay both rules on out-of-fold errors per fold from a rerun of calibration/cv_grid_study to count the fits saved and how often the winner changes, before writing any code.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: no; confidence: low
- **Sources:** https://doi.org/10.48550/arXiv.2405.03389 https://arxiv.org/abs/2405.03389 https://arxiv.org/html/2405.03389v2 https://arxiv.org/abs/1206.2248

#### A separate, shorter chain length for the fits that only choose the hyperparameters, with the final model at full length. dbarts::xbart keeps 200 draws per fit, with a burn-in of 200 at the start, 150 after a change of parameters and 50 between folds. Cooper et al. report that cross-validation results settle after a few hundred iterations, because Monte Carlo error is typically an order of magnitude below the uncertainty from the data. `hyperparameter-tuning#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `grid-search-cv`
- **Now:** Fold fits use the same chain length as the final model: 250 burn-in and 1000 kept sweeps by default, although only their posterior mean is used.
- **Claimed gain:** Not quantified in the sources. By counting sweeps, 250 + 200 instead of 250 + 1000 is about 2.8x fewer per fold fit. Keeping the full burn-in is deliberate.
- **Trade-offs:** The sampler is unchanged, but the out-of-fold errors get more Monte Carlo noise and the chosen point can change. Do not shorten the burn-in: FINISHED.md and ROADMAP.md record that r_pole and r_treemodel_high_p need more than 250 sweeps and that their ranking changed with the burn-in. xbart's sharing of burn-in between settings would save little here (burn-in is 20% of the sweeps) and would make builds depend on each other. k_fold_cv reports an error estimate for a given model, so its default should probably stay. The Gaussian process paper calls BART tuned with xbart its author's choice for convenience, fast and with a good log-loss profile, but with a different grid.
- **Suggested action:** Evidence for doing this before successive halving in the ROADMAP 2.2.0 item 'Smarter hyperparameter search for bartMachineCV': it is a simple setting that needs no search logic. Test on the cv_grid_study problems with 100, 200 and 500 kept draws: how often the chosen point changes compared with a change of seed, and the held-out error of the final model.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: no; confidence: medium
- **Sources:** https://cran.r-project.org/web/packages/dbarts/refman/dbarts.html https://doi.org/10.1007/s11222-024-10404-w https://arxiv.org/html/2310.07002v2 https://arxiv.org/html/2410.20289


<a id="least-squares-variance"></a>

### Residual variance of a linear regression

#### Factor each design once (per data set, and per fold in cross_validate_selection), keep the Householder vectors and their squared norms, and apply them to each permuted response. The residual sum of squares is the squared norm of the trailing n - rank elements of Q'y. `least-squares-variance#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `householder-qr`
- **Now:** permuted_inclusion_proportions, cross_validate_selection and permuted_fit (omnibus test, no covariates given) in bart_refits.cpp call prior_variance.estimate for every permuted response. Each call copies the design and redoes the whole Householder QR, about 2 n p^2 flops, although the predictors are unchanged.
- **Claimed gain:** Not benchmarked in the sources. By operation count (my derivation), a response costs O(n p) instead of O(n p^2): roughly p/2 times fewer flops for each response after the first, and 1 QR instead of 100 at the default num_permutations = 100. The share of total run time, which includes the Gibbs chains, is not measured.
- **Trade-offs:** Applying the same reflectors to y in the same order is the arithmetic done now, so keeping the current back-transformation and residual sum gives bit-identical results. Taking the sum from the tail of Q'y instead is equal only up to rounding. The reflectors need about n*p doubles for as long as the refits run (400 MB at n = 100,000, p = 500), but today every concurrent build holds its own copy, plus the working matrix. Builds are planned on several threads, so the factor must be built once under a lock or std::call_once. With impute = false the records used depend only on x, so they are shared too.
- **Suggested action:** Split least_squares_residuals into a factorization object (rows, reflectors, squared norms) and an apply step. Share one per data set in permuted_inclusion_proportions and permuted_fit, and one per Fold in cross_validate_selection. Test that the variances are bitwise equal to the current ones. Do this first.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://www.netlib.org/lapack/lug/node40.html https://mailman.stat.ethz.ch/pipermail/r-help/2005-April/069782.html

#### Blocked Householder QR with the compact WY representation: factor a panel of about 32-64 columns as now, then update the trailing columns and y with matrix products. The existing rule (skip a column whose remaining norm is below 1e-7 of its original norm) is applied inside the panel, whose columns are up to date when tested. `least-squares-variance#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `householder-qr`
- **Now:** Unblocked right-looking QR: every reflector is applied to each trailing column separately, so the whole trailing matrix passes through memory once per column (400 MB at n = 100,000, p = 500). The dot product is a plain scalar loop.
- **Claimed gain:** Indirect evidence from Eigen's benchmark (single precision, one thread, 2.6 GHz Core i7): blocked HouseholderQR against the poorly blocked ColPivHouseholderQR took 377 vs 2354 ms at 10000 x 1000 (6.2x) and 129 vs 163 ms at 10000 x 100 (1.3x). This is not a benchmark of bartMachine's loop, and pivoting accounts for part of the difference.
- **Trade-offs:** Same backward-stable method and same value up to rounding, but the last bits change, so seeded results change once. Eigen's HouseholderQR cannot be dropped in: it does no rank detection, and its matrix products choose block sizes from the detected cache sizes. Eigen's maintainer says that results can differ in rounding with cache size, which would break identical results on every processor. Use fixed panel and tile sizes with products written as kernels in bart_kernels.cpp. Little gain when p is below about 100.
- **Suggested action:** After the reuse finding, measure the share of one model's build time spent here at n = 100,000 and p = 100 and 500. If it matters, write a blocked version with fixed block sizes and a reproducible kernel, and compare it with lm on aliased designs.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://eigen.googlesource.com/mirror/+/refs/heads/master/doc/DenseDecompositionBenchmark.dox https://eigen.googlesource.com/mirror/+/refs/heads/master/Eigen/src/QR/HouseholderQR.h https://eigen.googlesource.com/mirror/+/refs/heads/master/Eigen/src/Householder/BlockHouseholder.h https://eigen.googlesource.com/mirror/+/refs/heads/master/Eigen/src/Core/products/GeneralBlockPanelKernel.h https://forum.kde.org/viewtopic.php%3Ff=74&t=130923.html

#### Compute ||v||^2 once per reflector, store the reflectors in the lower part of the working matrix as LAPACK does, and for ols_residual_variance take the sum of squares of the trailing part of Q'y. ols_residuals still needs the back-transformation. `least-squares-variance#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `householder-qr`
- **Now:** The reflect lambda recomputes sum_of_squares(v) for every trailing column, although v is fixed for the whole step. Each v is also copied into its own array in addition to the working matrix. For the variance, all reflectors are applied backwards to form residuals that are only squared and summed.
- **Claimed gain:** Not quantified in the sources. By operation count (my derivation), each trailing column now costs about 6m flops (dot, squared norm, update) and would cost about 4m: one third fewer. Storing in place would roughly halve peak memory. Skipping the back-transformation saves only O(n p).
- **Trade-offs:** Caching the squared norm and storing in place are bit-identical. The tail sum changes the last bits only. Superseded in part by a blocked QR, but it is a change of a few lines with no risk.
- **Suggested action:** Pass the precomputed squared norm to reflect now, with a test that results are bitwise unchanged. Make the storage change together with the reuse finding.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://www.netlib.org/lapack/lug/node40.html

#### Update the QR by a block of columns: factor the intercept and the p - k unpermuted columns once, then for each permutation apply Q' to the k permuted columns and continue the Householder steps on those columns and y. `least-squares-variance#local-20261217.4`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `householder-qr`
- **Now:** permuted_fit with covariates given (cov_importance_test) permutes the rows of k columns and refactors all p columns for each of the 100 default permutations.
- **Claimed gain:** The sources say updating can be much faster than refactoring, but I could not read their figures. By operation count (my derivation), a permutation costs about 4 n p k + 2 n k^2 flops instead of 2 n p^2, or about p/(2k) times fewer when k is much smaller than p.
- **Trade-offs:** Residuals depend only on the span of the columns, so the value is the same up to rounding. The columns are processed in another order, so when a column is close to the 1e-7 tolerance a different one could be dropped and the value could change slightly. With impute = false and missing values in the permuted columns, the records used change with each permutation, so fall back to the full QR. No gain when most columns are permuted.
- **Suggested action:** Build on the factorization object of the reuse finding: let it append columns to a shared, read-only factor. Use it in permuted_fit when columns is not empty.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://eprints.maths.manchester.ac.uk/1192/ https://doi.org/10.1007/978-3-540-75755-9_17

#### TSQR over the folds: compute the R factor of [1, X, y] for the records of each fold once, then for each training set factor the stack of the other K - 1 small R factors with the same aliasing rule. The residual sum of squares is the squared norm of what remains of the y column. `least-squares-variance#local-20261217.5`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `householder-qr`
- **Now:** Folds::make estimates the variance from a new QR of each training set, so K folds cost about K - 1 QRs of the whole data.
- **Claimed gain:** Not benchmarked for this use in the sources. By operation count (my derivation), about K - 1 times fewer flops when n/K is much larger than p: 4x for 5 folds, 9x for 10. The TSQR paper claims practical speedups over LAPACK without a figure in its abstract; its 6.7x is against ScaLAPACK in parallel.
- **Trade-offs:** TSQR is reported to be as stable as Householder QR, unlike downdating X'X across folds, which is cheaper still but squares the condition number. Values agree up to rounding only. Not applicable when impute = true and data are missing, because each training set has its own column means. Fold R factors must keep all columns, with aliasing decided only in the final stack. y must be scaled by each training set's range afterwards. No gain when n/K is close to p, and the builds of the folds dominate the time in most uses.
- **Suggested action:** Lower priority than reuse across permuted responses. First measure the share of the variance estimate in k_fold_cv at n = 100,000, p = 500; implement only if it is noticeable.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: low
- **Sources:** https://arxiv.org/abs/0808.2664 https://doi.org/10.1137/080731992 https://arxiv.org/abs/0809.2407 https://arxiv.org/abs/2401.13185 https://doi.org/10.1002/cem.70008


<a id="mcmc-diagnostics"></a>

### Convergence diagnostics of chains

#### Hybrid: keep the direct sums for a fixed number of first lags, and if the sequence has not stopped, compute all lags by zero-padded FFT. The power spectra of the split chains can be averaged before a single inverse FFT, and two real chains can share one complex FFT, because only the average autocovariance is used. `mcmc-diagnostics#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `geyer-ess`
- **Now:** effective_size() computes each autocovariance as a scalar lagged product, lag by lag, until a pair of Geyer's sequence is negative. The between-chain variance is in the combined autocorrelation, so when chains disagree it stays positive for many lags and the loop can run to nearly all n lags: O(n^2) per split chain, three times per quantity (bulk, and the two tail indicators).
- **Claimed gain:** Asymptotic O(n^2) to O(n log n); no numeric timing in the sources. The ess-bench report says the non-FFT version shows its quadratic worst case in slow-mixing chains and that the FFT solves it, but for chains of 100,000 draws. Arithmetic from the code, not a measurement: one chain of 10,000 draws gives two halves of 5,000, so up to about 25 million multiply-adds per ESS and about 3.9 billion for 52 quantities x 3. At 1000 draws in one chain it is about 0.25 million per ESS, where the gain is negligible.
- **Trade-offs:** Same biased (divide by n) autocovariances and the same truncation, equal within rounding, not bit for bit; a pair sum within rounding error of 0 could truncate differently. The switch must depend on the lag count, never on time, and the FFT must be scalar code with contraction off to keep results independent of threads and processor. Contrary evidence: a ParetoSmooth.jl maintainer comment reports that the FFT was the slowest method in their earlier MCMCChains benchmarks, so an FFT-only version could be slower for chains that mix well; hence the hybrid. Needs an FFT: PocketFFT (BSD-3-Clause, C++11, header-only) can be copied, or Eigen's unsupported FFT (MPL-2.0) comes with the existing RcppEigen dependency. fft_factor and fft_work are not declared in R_ext/Applic.h.
- **Suggested action:** First record how many lags are used, and the time spent here against the evaluation of the trees, on real fits with 1000 and 10,000 draws. If many lags are common, try a lagged dot product with four running totals (as in bart_kernels.cpp) and then the hybrid, tested against posterior. Separately, ?bart_machine_convergence_diagnostics says the autocorrelations are computed by FFT, which the C++ code no longer does: correct the help or adopt the hybrid.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://ubc-stat-ml.github.io/ess-bench/report.html https://doi.org/10.1214/20-BA1221 https://arxiv.org/abs/1903.08008 https://arxiv.org/html/1903.08008v5 https://arxiv.org/html/2406.15874v3 https://raw.githubusercontent.com/stan-dev/math/develop/stan/math/prim/fun/autocorrelation.hpp https://github.com/TuringLang/ParetoSmooth.jl/issues/44 https://www.dsprelated.com/showarticle/97.php

#### Compute the normal scores once per total number of draws and share them between all quantities: the score is a function of the rank and N only. Ranks are multiples of 1/2 (ties are averaged), so a table of at most 2N - 1 entries covers all cases; whole ranks can be filled first and half ranks on demand, and symmetry halves the work. Alternatively evaluate Wichura's AS 241 once per value instead of three Halley steps. `mcmc-diagnostics#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `rank-normalized-rhat`
- **Now:** rank_normalize() calls normal_quantile_exact() once per distinct value, twice per quantity (the draws and the folded draws). Each call takes a rational start and three Halley steps with an erfc and an exp each.
- **Claimed gain:** Not quantified in any source. By counting, about 100 sets of N quantiles (50 quantities x 2) become one or two.
- **Trade-offs:** The table holds the same function values, so results stay bit-identical; AS 241 (about 16 digits according to R's documentation) would agree only within rounding. The table needs a small cache passed through convergence() and to be read-only if quantities are ever run in parallel. The saving is probably milliseconds to tens of milliseconds in total, and evaluating the trees at the 50 rows may dominate, so this has low priority.
- **Suggested action:** Profile bart_convergence_cpp with 52 quantities of 10,000 draws; if the quantiles are a visible share, build the table in bart_convergence_cpp and pass it to convergence().
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://doi.org/10.1214/20-BA1221 https://arxiv.org/abs/1903.08008 https://search.r-project.org/R/refmans/stats/html/Normal.html https://raw.githubusercontent.com/stan-dev/posterior/master/R/convergence.R

#### Sort (value, index) pairs with boost::sort::spreadsort::float_sort, a radix and comparison hybrid that BH already ships, and derive the other orders from that one sort: the values directly, and the folded order by merging the two sides of the median in O(N). `mcmc-diagnostics#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `rank-normalized-rhat`
- **Now:** Each quantity is sorted three times with std::sort: an index sort of the split draws with an indirect comparison, a sort of the values for the median and quantiles, and an index sort of the folded draws.
- **Claimed gain:** Boost's documentation claims float_sort is roughly 2X faster than std::sort, with the fastest cases at N >= 10,000, and falls back to a comparison sort below about 1000 elements; its timings are from old machines. Dropping from three sorts to one is a count from the code, not a measurement.
- **Trade-offs:** Tied draws get average ranks, so the order within ties does not matter and the results stay identical. With an odd number of draws per chain the split drops the middle draw while the median uses all draws, so the reuse must skip those draws. The radix gain is at the top of bartMachine's range (10,000 draws) and little or none at 1000. More code for a step that is probably not the bottleneck.
- **Suggested action:** Only after profiling shows that sorting matters: try the single sort with reuse first (no new header), then float_sort.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://www.boost.org/doc/libs/release/libs/sort/doc/html/sort/single_thread/spreadsort.html https://raw.githubusercontent.com/eddelbuettel/bh/master/inst/include/boost/sort/spreadsort/float_sort.hpp https://cran.r-project.org/package=BH

- `geweke-ar-spectrum`: no faster acceptable found. Needs only floor(10 log10 n) lags (at most 40 for n = 10,000), where direct sums are appropriate, then an O(order^2) Levinson-Durbin recursion, the same scheme as R's ar.yw. Batch means or another spectral estimator would change the z-score and break agreement with coda.

<a id="node-statistics"></a>

### Residuals, partitions and sums of a node

#### Accumulate the residual sums of all leaves of the tree in the same pass as next_residuals, by the 16-bit leaf label, into 4 private sets of accumulators (record i goes to lane i % 4), combined in a fixed order. The sums of all current leaves are then known before the proposal: a prune needs no pass over records, a grow needs only its partition, and sample_leaf_values needs no gather. `node-statistics#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `indexed-sums`, `incremental-residuals`
- **Now:** next_residuals makes one dense pass per tree; afterwards every leaf's sum is gathered through its list of records (sum_at), so nearly all n residuals are read a second time through indices.
- **Claimed gain:** dbarts development notes, for replacing its gather by the fused pass with 4 accumulators: 1.41-1.43x at n = 1e5 and 1.49-1.54x at n = 1e6 on Zen 2; on an M1 Max 1.06-1.10x at n = 1e5, 1.23-1.25x at n = 1e6, a 3-5% loss on pure-noise data at n = 1e5, and 1.810 to 1.524 ms per iteration (0.84) at n = 10,000, p = 10, 75 trees. With one accumulator it was a loss at n = 1e5 (0.92-0.95). faststochtree reports that label-indexed buffers, then 4 lanes, brought its n = 50,000 fit to 56 s (about 8x its naive version, cumulative with earlier steps).
- **Trade-offs:** Same posterior, but another order of summation, so seeded draws change in the last bits and may eventually diverge from the previous release; results stay independent of threads and instruction set if the lane rule and the order of combination are part of the kernel's definition. dbarts gathers through a shuffled index buffer, while bartMachine's record lists are ascending (stable partition), which prefetchers like, so the gain here may be clearly smaller. Many leaves or small n favour the gather; a threshold on n or on the number of leaves must not depend on the processor. The dbarts numbers are from its own design notes, not a publication.
- **Suggested action:** Investigate first: add a next_residuals variant that also fills per-slot sums with 4 lanes, and time it with cpp_tests/bench_kernels.cpp and whole fits at n = 200, 1,000, 5,000 and 50,000 under the ABBA keep rule, on AVX2 and arm64. Write it independently: dbarts is GPL; faststochtree's 4-lane loop is MIT.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://raw.githubusercontent.com/vdorie/dbarts/main/docs/design/memory-wall-frontier.md https://andrewherren.github.io/posts/2026-04-23-bart-laptop/ https://raw.githubusercontent.com/andrewherren/faststochtree/main/src/mcmc.cpp https://arxiv.org/html/2410.23244v3 https://doi.org/10.48550/arXiv.2410.23244

#### Set the node's sum to the sum of its daughters' sums, for both grow and prune. One gather over the node's records disappears from each such step (after a rejected grow or an accepted prune, the leaf draw reuses the same value). `node-statistics#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `indexed-sums`
- **Now:** ln_likelihood_ratio_grow calls response_sum for the node and for both daughters. For a grow the daughters' sums come from partition and the node is gathered again; for a prune all three are gathered.
- **Claimed gain:** Not quantified by the sources for this step. From the code: one pass over the proposed node's records less per grow or prune step, which are 5/9 of the steps on split trees and all steps on stumps. LightGBM uses the same additivity (histogram subtraction), bartz computes the parent as left + right, and faststochtree's prune adds the two children.
- **Trade-offs:** Adding daughters has no cancellation, so accuracy is as good as now; deriving a daughter by subtraction would be less safe (bartz avoids it for precisions). The last bits of seeded results change, so it needs a release note and updated reference results. The gain shrinks as trees get more leaves. If the fused leaf sums above are adopted, this item is absorbed by them.
- **Suggested action:** Try it first as it is a change of a few lines: in ln_likelihood_ratio_grow, set node->sum = s_l + s_r and has_sum, then time fits with scripts/benchmark_versions.R and rerun the exact-posterior check.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://raw.githubusercontent.com/bartz-org/bartz/main/src/bartz/mcmcstep/_step.py https://lightgbm.readthedocs.io/en/latest/Features.html https://raw.githubusercontent.com/andrewherren/faststochtree/main/src/mcmc.cpp

#### Two parts. (1) A separate kernel for the root: read the 16-bit codes and the residuals contiguously, compare 16 codes at once and add the residuals under the mask into 4 lanes by position, with no index and no compaction. (2) For other nodes, accumulate the two sums and the count directly, as the records are needed only after acceptance. `node-statistics#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `branchless-partition`
- **Now:** For every proposal, codes and residuals are loaded one by one through the node's record list, residuals are written to both of two buffers, and the buffers are summed in a second pass, also at the root, where the list is always 0..n-1.
- **Claimed gain:** Not quantified for this step. dbarts keeps a separate SIMD range kernel (partitionRange) next to the indexed one. Its notes put partition at 20.8-22.0% of a sweep, and its x86 microbenchmark at n = 50,000 gives 0.667 ns per element for a gathered sum through shuffled indices, 0.258-0.284 contiguous scalar and 0.065-0.076 contiguous SIMD.
- **Trade-offs:** Same posterior; the order of summation changes (lanes by position in the node instead of by position in the daughter), so the last bits of seeded results change, but they can be defined identically for scalar, SSE2, NEON and AVX2. Root proposals are common because trees are small (every step of a stump, every prune or change of a two-leaf tree), but their share is not measured. Part (2) may gain nothing, as the gathers remain. More code: a new kernel in each version, with the wrap-around of missing codes and the 32-bit codes handled.
- **Suggested action:** Count how many partitioned records belong to root proposals in typical fits; if it is a large share, prototype the root kernel and keep it under the 2% rule. Do not copy dbarts code (GPL).
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://raw.githubusercontent.com/vdorie/dbarts/main/docs/design/kernel-vocabulary.md https://raw.githubusercontent.com/vdorie/dbarts/main/docs/design/data-layout.md https://raw.githubusercontent.com/vdorie/dbarts/master/src/misc/partition_avx2.c https://raw.githubusercontent.com/vdorie/dbarts/main/docs/design/memory-wall-frontier.md

#### Keep only the residual and roll it in place: r[i] = (r[i] - new fit of the last tree) + old fit of the next tree. The running total is needed only once per sweep (latent responses of classification) and is y less the full residual there. `node-statistics#local-20261217.4`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `incremental-residuals`
- **Now:** Per tree, the pass reads y and the running total, and writes both the total and the residuals: three double arrays plus two label arrays.
- **Claimed gain:** Not quantified. bartz and faststochtree update a single residual array this way. From the code, the double-precision traffic of the pass falls from three arrays to one, which should matter once they leave the L1 or L2 cache. flexBART's authors credit running fits and residuals for most of their speedup over the BART package, but bartMachine already has that part.
- **Trade-offs:** Same posterior, other rounding, so seeded results change in the last bits. Rounding errors accumulate in r as they do now in the running total, at double precision; recomputing once per sweep would bound them. Classification must rebuild r after the latent draws in each sweep. dbarts calls its own residual pass already close to bandwidth-bound at about 15% of the run time, so the possible gain is limited.
- **Suggested action:** Prototype together with the fused leaf sums, since both rewrite the same kernel and both change the last bits: one release then carries one change of seeded results.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://raw.githubusercontent.com/bartz-org/bartz/main/src/bartz/mcmcstep/_step.py https://raw.githubusercontent.com/andrewherren/faststochtree/main/src/mcmc.cpp https://raw.githubusercontent.com/vdorie/dbarts/main/docs/design/data-layout.md https://arxiv.org/html/2211.04459v3 https://doi.org/10.1080/10618600.2024.2431072 https://arxiv.org/abs/2211.04459

#### Single-precision running residual with sums accumulated in double (dbarts 1.0-0 storage = "single"; bartz and faststochtree use single precision by default). `node-statistics#local-20261217.5`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `incremental-residuals`, `indexed-sums`
- **Now:** Residuals, response and running total are double precision.
- **Claimed gain:** dbarts: 1.10x (Ryzen 3700X) and 1.17x (M1 Max) with one thread, 1.30x and 1.19x with 4 chains, all at n = 1e6. faststochtree: about 1.5x at n = 50,000 for changing everything from double to float in an unoptimized version.
- **Trade-offs:** Breaks the rule that accuracy is at least as good: dbarts estimates a relative RMS drift of 7.9e-8 times the square root of the number of sweeps. It found no detectable bias in RMSE, coverage or sigma, but checked only Gaussian responses and offers the option only there. The measured gain of dbarts is at sizes far above bartMachine's usual ones.
- **Suggested action:** Do not adopt now. Reconsider only as an opt-in for very large n, for example with the GPU backend of 2.5.0, after the exact changes above.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: no; confidence: medium
- **Sources:** https://raw.githubusercontent.com/vdorie/dbarts/main/docs/design/reduced-precision-storage.md https://raw.githubusercontent.com/vdorie/dbarts/main/inst/NEWS.Rd https://andrewherren.github.io/posts/2026-04-23-bart-laptop/ https://arxiv.org/html/2410.23244v3 https://doi.org/10.48550/arXiv.2410.23244


<a id="parallel-scheduling"></a>

### Parallel chains and refits

#### No barrier: workers run until the queue is empty or a stop flag is set, while only the calling thread looks for interrupts and prints, about every 100 ms, between its own sweeps or while it waits for the others at the end. This is the pattern of RcppThread, whose owner thread waits with a timeout and checks for interrupts while the workers continue. `parallel-scheduling#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `dynamic-job-queue`
- **Now:** All workers leave the parallel region about every 100 ms so that the calling thread can look for an interrupt and print. A worker stops only after its current advance(), so everyone waits for the slowest one. advance() is a whole Gibbs sweep, and also a job's start (plan(): copying the fold's rows, the QR for sigma^2) and its end (finish(), prediction of the test rows).
- **Claimed gain:** Not quantified in the sources for this case. Own estimate, not a measurement: with sweeps of length s whose ends fall evenly, the idle share is about (s/2)/(100 ms + s). ROADMAP's per-tree times (1.4.5 engine, one core) give s = 1.65 ms at n = 5,000 and 17.5 ms at n = 50,000 with 50 trees, 70 ms with 200 trees: about 1%, 7% and 21% idle. The C++ engine is 2.7 to 3 times as fast, so roughly 0.3%, 3% and 10%. Long plan() or finish() steps in refits add to this.
- **Trade-offs:** Same draws: jobs have their own streams and are stored by index. Negligible gain for n in the low thousands. It changes a safety rule of bart_parallel.h (nothing in a region may call R): the check would run on the calling thread inside the region, its exception must be caught there and rethrown after the region, and progress needs atomics since it would be read while workers write. The guarantee that the calling thread is R's thread must hold (OpenMP's thread 0 is the calling thread). The response to Ctrl+C is as fast as now, except while the calling thread is in a long plan() or finish(), as today. A cheaper partial fix is a longer slice, e.g. 250 ms as in the RcppThread paper, which cuts the idle share by about half and slows the response to Ctrl+C.
- **Suggested action:** First measure the idle share: add up, per slice, the time each worker waits at the end of the region, for fits with n = 5,000 and 50,000, 50 and 200 trees, and for cov_importance_test() with large p, on 4, 12 and 32 threads. Change run_jobs only if it is above about 2% (the repository's keep rule). Keep OpenMP; no dependency on RcppThread is needed.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://doi.org/10.18637/jss.v097.c01 https://ar5iv.labs.arxiv.org/html/1811.00450 https://raw.githubusercontent.com/tnagler/RcppThread/main/inst/include/RcppThread/ThreadPool.hpp https://arxiv.org/html/2605.25340

#### Longest processing time first (LPT): give run_builds an order of the builds by decreasing expected cost (number of trees times training rows; iterations are equal), keeping the chains of a build next to each other and the results stored by index. `parallel-scheduling#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `dynamic-job-queue`
- **Now:** Jobs start in index order (list scheduling). In cross_validate() the number of trees varies fastest (50, 200, 50, 200, ...), so the last job to start is a 200-tree one, and other cores idle while it finishes. rmse_by_num_trees() also mixes sizes, and with increasing sizes its largest models come last.
- **Claimed gain:** The sources give worst-case bounds relative to the optimum, not timings: list scheduling 2 - 1/m, LPT 4/3 - 1/(3m) for m machines. Own hand calculation, not a measurement, for the default regression grid (5 folds x 18 points = 90 one-chain builds, cost taken as proportional to the number of trees, a 50-tree build = 1 unit): 21 units now against 19 with LPT on 12 cores, and 9 against 8 on 32 cores, so about 10% less time. At most about 5% on 4 cores.
- **Trade-offs:** Same results: seeds depend on the fold or build index, not on the order of execution (unseeded runs are random anyway). Sorting by cost separates builds of one fold, so more folds are in memory at once and a fold may be rebuilt, because Folds keeps only weak pointers and drops a fold that no build uses; a stable sort by trees then by fold limits this. No gain where all builds cost the same (k_fold_cv, permutation tests, replicates, chains of one model).
- **Suggested action:** Sort the builds in cross_validate() and rmse_by_num_trees() by decreasing number of trees through a permutation applied in plan and use. Time bartMachineCV() with its default grid on 12 and 32 threads before and after, and check that the output is identical. Relevant also to the 2.2.0 search item of ROADMAP.md (random search, successive halving), whose fits differ more in cost.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://doi.org/10.1137/0117039 https://ar5iv.labs.arxiv.org/html/1801.05489 https://en.wikipedia.org/wiki/Longest-processing-time-first_scheduling https://en.wikipedia.org/wiki/List_scheduling


<a id="partial-dependence"></a>

### Partial dependence of tree ensembles

#### Exact one-pass partial dependence (the idea of FastPD / Woodelf++, specialised to one predictor). Per tree, route the rows once: at a split on another predictor, divide the rows as now; at a split on the plotted predictor, send the rows to both daughters and narrow the range of grid values that reaches each. At a leaf, add leaf value x number of rows to the grid values in its range, then divide by the number of rows. A tree without the predictor contributes one constant to all values. Design suggestion of this review, not from the sources: with blocks of 64 rows, a node's rows fit in one 64-bit mask and a leaf needs only a count of bits. The subset machinery of FastPD (2^depth subsets) is not needed for a single predictor. `partial-dependence#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `brute-force-pd`
- **Now:** For each of up to 11 quantiles, copies every block of 64 rows with the predictor overwritten and evaluates every tree of every kept draw: O(values x rows x trees x splits) per draw. Trees that never split on the predictor are re-evaluated for every value although their contribution is the same.
- **Claimed gain:** Operation count (our derivation, not measured): about 1 pass over the rows instead of 11 with the default levs, so at most roughly 11x, growing with the number of values. Less the more trees split on the predictor, as both daughters then keep all rows. Sources, at far larger sizes and against Python: exact PDP with 5 values on IEEE-CIS (472,432 rows, 100 trees, depth up to 6) 58.5 min in scikit-learn, 99 s in FastPD, 14.5 s in Woodelf++ on CPU (Woodelf++ Table 2). These ratios do not transfer to bartMachine's vectorised C++.
- **Trade-offs:** Same empirical average for prop_data = 1, equal to floating-point tolerance but not bit for bit, because the order of summation changes. Row counts are integers, so results need not depend on threads or instruction set if trees are added in a fixed order. Must reproduce the routing of missing values in other predictors (missing_right) and the zeroed M_ missingness dummy, which is a fixed value that sends all rows one way. With prop_data < 1 the code draws a new random share of rows for every value, so a single pass does not apply as is: either keep the current code there, or draw one share for all values, which changes the seeded results and the Monte Carlo error. A full-data pass would cost about as much as prop_data = 0.1 does now, so the argument would matter less. The gain is not in fitting: pd_plot is an occasional call, so total user benefit depends on model size and number of plots.
- **Suggested action:** Not in ROADMAP.md. Prototype the one-pass version in bart::partial_dependence for share_of_rows = 1, check it against the current code to 1e-10 (regression, classification, missing data, M_ dummies, factors), and time both at n of 500, 5,000 and 50,000 with the default 50 trees and 1,000 draws. Adopt if the measured gain is worth the extra code. Cheaper first step: evaluate trees that do not split on the predictor once instead of once per value.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://doi.org/10.24963/ijcai.2026/562 https://www.ijcai.org/proceedings/2026/562 https://arxiv.org/html/2605.14578 https://doi.org/10.48550/arXiv.2410.13448 https://arxiv.org/html/2410.13448 https://proceedings.mlr.press/v267/liu25bm.html


<a id="permutation-selection"></a>

### Variable selection and tests with a permutation null

#### Optional sequential stopping. Simplest: the 'certain' rule of rfvimptest, which stops once the decision of the full test at alpha cannot change. Alternatives: Besag-Clifford p-values (stop at h exceedances), or the betting tests of Fischer and Ramdas, which can also stop early to reject. `permutation-selection#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `permutation-test-fit`
- **Now:** Always runs all num_permutations (100) refits, each with the model's full number of trees, chains and draws, even when it is clear early that the test will not reject.
- **Claimed gain:** Hapfelmeier et al., random forests, maximum 500 permutations: SPRT, SAPT and sequential p-values used about 35-43 permutations under H0 and kept about 97-99.9% of the power. 'Certain' saved least (255 and 475 of 500 for two informative predictors). Fischer and Ramdas: mean 85 (binomial) and 147 (mixture) of at most 5000 on one real data set. Own calculation, not measured: with 100 permutations, alpha 0.05 and a true null, the decision-preserving rule needs about 22 refits on average (the 6th exceedance settles it); when the effect is real it saves at most about 5.
- **Trade-offs:** The reject / do not reject decision at the chosen alpha is the same with the decision-preserving rule, but the p-value is then a sequential one and the histogram has fewer null samples, so it must be an option that is off by default. SPRT, SAPT and betting rules can change decisions and lose a little power. To stay identical for any number of threads, the stopping rule must be applied in the order of the permutation index and results after the stopping index discarded, which wastes up to about threads - 1 refits; run_builds needs a way to cancel queued builds. Little gain when the machine has as many cores as permutations, or when the effect is real.
- **Suggested action:** Add an option such as early_stop = FALSE to cov_importance_test() and linearity_test() with the decision-preserving rule evaluated in index order. Check it with calibration/inference/null_rates.R. Not in ROADMAP.md yet.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: no; confidence: medium
- **Sources:** https://ar5iv.labs.arxiv.org/html/2206.01284 https://arxiv.org/abs/2206.01284 https://doi.org/10.1016/j.csda.2022.107689 https://cran.r-project.org/web/packages/rfvimptest/refman/rfvimptest.html https://arxiv.org/html/2401.07365v5 https://doi.org/10.1093/jrsssb/qkaf014 https://doi.org/10.1093/biomet/78.2.301 https://arxiv.org/abs/2401.07365

#### Factor X once per data set or fold, keep the reflections and the records used, and apply them to each permuted response: O(n p) per permutation. Every reflection depends only on X, so the same operations on the response column should give the same bits. `permutation-selection#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `permutation-null-inclusion`, `permutation-test-fit`
- **Now:** With the default s_sq_y = "mse" and p < n, every permuted response calls PriorVariance::estimate, which runs a new Householder QR of the same X (least_squares_residuals in bart_model.cpp), O(n p^2) each: 100 times per selection and 100 times per fold in the cross-validated selection.
- **Claimed gain:** Not quantified by a source; the lecture notes only say that factoring is the main cost and that another right-hand side is cheap. By operation counts the OLS step falls by a factor of order p. The effect on total time is probably negligible at small p and may be noticeable when p is in the hundreds with n not much larger; this was not measured.
- **Trade-offs:** Stores up to n x p doubles of reflections per data set or fold, shared read-only between threads. No gain for p >= n (the variance is used), s_sq_y = "var", a given sig_sq_est or classification, nor for cov_importance_test() of given covariates, where X itself is permuted.
- **Suggested action:** First profile var_selection_by_permute() at p of about 20, 100 and 300 to see the share of least_squares_residuals. If it matters, split that function into a factorization object and a solve, and test that results are bit-identical.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://www.cs.cornell.edu/courses/cs6210/2025fa/lec/2025-09-29.html

#### No permutations: fit the sparse Dirichlet (DART) prior about 10 times and separate relevant from irrelevant predictors by hierarchical clustering of their split counts (DART VC-measure, Ye and Li 2025). `permutation-selection#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `permutation-null-inclusion`
- **Now:** 10 fits on the data plus 100 on permuted responses (20 trees each) to set the cutoffs; with cross-validation again in every fold.
- **Claimed gain:** The paper (n 500-2000, p 102-459, 20 trees, 10 + 50 permutation fits) puts permutation selection at about 6 times the cost of the DART VC-measure and 60 times that of one DART fit. With bartMachine's 10 + 100 fits the ratio of fits would be 11 (own calculation). These are counts of fits and draws, not timings of bartMachine.
- **Trade-offs:** Another selection rule on another prior: no permutation null and no alpha. The authors report the best F1 of all methods compared, including the three rules of Bleich et al. (2014), in their own simulations. Luo and Daniels found that DART's median probability model is less stable with correlated predictors and for probit: recall 0.80 against 1 for permutation at p = 50. It needs the DART prior, which bartMachine does not have yet, so it can only be an additional method.
- **Suggested action:** Extend the ROADMAP.md item "Sparse Dirichlet (DART) split prior" (2.2.0): besides reporting split probabilities, evaluate the VC-measure over about 10 DART fits against var_selection_by_permute(), including correlated predictors and classification.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: no; confidence: medium
- **Sources:** https://arxiv.org/html/2509.07121 https://doi.org/10.48550/arXiv.2509.07121 https://github.com/mattsheng/BayesVC https://ar5iv.labs.arxiv.org/html/2112.13998 https://doi.org/10.1214/23-STS900 https://arxiv.org/abs/2112.13998 https://www.ncbi.nlm.nih.gov/pmc/articles/11395240

#### (b + 1) / (B + 1), which counts the observed fit among the permutations and cannot be 0. `permutation-selection#local-20261217.4`

- **Decision:** adopt (approved), planned for v2.2.0. Wrong formula, confirmed in the code
- **For:** `permutation-test-fit`
- **Now:** pval = b / (B + 1), where b is the number of null fits at least as good as the model's (bart_package_f_tests.R line 134). It can be exactly 0.
- **Claimed gain:** None; this is about robustness, not speed. Phipson and Smyth: such p-values are commonly understated by about 1/m for m permutations.
- **Trade-offs:** Every reported p-value rises by 1 / (B + 1), about 0.0099 with 100 permutations, so documented values change. Own calculation for exchangeable statistics without ties: with B = 100, rejecting when p < 0.05 now has level 6/101 = 5.9%, and 5/101 = 5.0% after the change. null_rates.R does not show this, because it uses 39 permutations and counts p <= 1/40, the cutoff that is right for the current formula.
- **Suggested action:** Change the numerator to b + 1, update the help page, the vignette's p-values and the cutoff in calibration/inference/null_rates.R, and note it in NEWS. Do it before or together with any sequential stopping.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: no; confidence: high
- **Sources:** https://arxiv.org/abs/1603.05766 https://doi.org/10.2202/1544-6115.1585

- `selection-thresholds`: no faster acceptable found. Trivial: arithmetic on a p x 100 matrix, negligible next to the fits; nothing faster is needed.

<a id="posterior-intervals"></a>

### Quantiles of posterior and predictive draws

#### Invert the mixture CDF directly: solve mean_g Phi((q - f_g) / sigma_g) = p for p = (1 - coverage)/2 and 1 - (1 - coverage)/2. Bracket the root between the smallest and largest component quantiles f_g + sigma_g * z_p, start from the normal with the mixture's mean and variance, and use Newton steps (the mixture density is the derivative) safeguarded by bisection. This is the conditional Monte Carlo (Rao-Blackwellized, mixture-of-parameters) quantile estimator. `posterior-intervals#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `monte-carlo-mixture-quantile`
- **Now:** For each row, num_draws_per_row (default 1000) times: pick a kept draw g at random, draw N(f_g, sigma^2_g), then take two type-7 sample quantiles. The result has Monte Carlo error on top of the posterior's own error.
- **Claimed gain:** Not quantified in wall-clock against simulation by any source. Accuracy: Nakayama (2014) proves the asymptotic variance is no larger than for simple sampling and reports confidence intervals 60-80% narrower in its example (p = 0.8 to 0.99). Krueger et al. report that the mixture-of-parameters approximation with few draws beats much larger samples under other approximations. My own arithmetic, not from a source: the 2.5% quantile of 1000 normal draws has a standard error of about 0.085 sigma, so reaching 0.005 sigma by simulation takes roughly 290,000 draws per row, against a few passes over the 1000 kept draws here.
- **Trade-offs:** Estimator change, not a pure speedup: same target distribution, but every returned interval changes because the simulation noise disappears. The gain is at equal accuracy. Against the default 1000 draws the wall-clock could go either way: a few Newton steps for two quantiles need several thousand scalar normal CDF and density evaluations, against 1000 ziggurat normals and uniforms, so it must be benchmarked; a vectorized CDF kernel would help but must give the same bits on SSE2, NEON and AVX2. Cost grows with the number of kept draws instead of num_draws_per_row. Robustness gains: no seed or RNG streams needed, results independent of threads by construction, intervals nested in conf_level. Details to settle: num_draws_per_row loses its meaning (deprecate it, or keep simulation as an option); conf_level = 1 gives infinite bounds where the code now returns the sample extremes; normal_cdf() clamps at 1e-14, which matters only for extreme levels. The error from the finite, autocorrelated posterior draws remains. The closest published use (van Leeuwen et al. 2026, in mice) has only 10-50 components and reports 413 ms for 1000 rows with m = 50 and 20 bisection steps, in R.
- **Suggested action:** Prototype in prediction_intervals() and time it per row at 1000 and 10,000 kept draws against the current code at 1000 draws, checking against nor1mix::qnorMix and a very large simulation. If it is slower at the default, the cheap fallback is stratification: cycle through the kept draws instead of choosing them at random, which saves a uniform per draw and reads the block in order (this also changes the numbers).
- Applies at bartMachine's sizes: yes; keeps the results' distribution: no; confidence: medium
- **Sources:** https://scitepress.org/PublishedPapers/2014/51097/pdf/index.html https://doi.org/10.5220/0005109702800285 https://arxiv.org/html/2612.05868 https://arxiv.org/abs/2612.05868 https://ar5iv.labs.arxiv.org/html/1608.06802 https://doi.org/10.1111/insr.12405 https://search.r-project.org/CRAN/refmans/nor1mix/html/pnorMix.html https://arxiv.org/abs/1608.06802

#### One function for both quantiles: (a) for the lower quantile select the upper of its two neighbouring ranks, then take max_element over the 2.5% below it, instead of min_element over the 97.5% above; (b) select the two ranks jointly (multiple quickselect), so that the first partitioning passes are shared. Restricting the second nth_element to the part above the first rank is a simpler version of (b), but saves only about 2.5% of the range. `posterior-intervals#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `selection-quantile`
- **Now:** quantile_type7 is called twice per row. Each call runs std::nth_element over all draws, then min_element over everything above the selected rank. For the 2.5% quantile that last scan covers 97.5% of the draws.
- **Claimed gain:** Not quantified in a source at these sizes. My own count of expected comparisons with random pivots for two extreme ranks: about 4n + n (two selections plus the scan) falls to about 3n jointly, or to about 4n with (a) alone. Prodinger gives exact formulas for the joint selection of two ranks.
- **Trade-offs:** Order statistics are exact, so the returned values are the same (the engine's draws contain no NaN; only the sign of a zero could differ in a tie). (a) is a few lines with no dependency. (b) needs a small hand-written multiselect with a guard against quadratic behaviour, which std::nth_element already has. The gain matters only when the posterior draws are cached; otherwise evaluating the trees probably dominates (not measured).
- **Suggested action:** Do (a) first and benchmark calc_credible_intervals() on cached draws; try (b) only if selection still shows in the profile. Keep the test that compares with R's quantile(type = 7).
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://www.cs.auckland.ac.nz/~mcw/Teaching/refs/sorting/multiple-quickselect.pdf

#### A vectorized quickselect: x86-simd-sort's qselect (AVX2 and AVX-512), or Google Highway's vectorized sort code, which also covers NEON. `posterior-intervals#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `selection-quantile`
- **Now:** std::nth_element, a scalar introselect in libstdc++.
- **Claimed gain:** x86-simd-sort 2.0 release notes: up to 6x over std::nth_element for 64-bit data with AVX-512, depending on K/N; no array size given. The 4.0 notes claim up to 7x for AVX2 on 64-bit data, but against std::sort and for sorting and selection together. Nothing found at 1000 to 10,000 doubles.
- **Trade-offs:** Order statistics are exact, so results would be the same on every processor although the code paths differ. But x86-simd-sort does nothing for ARM Macs, its AVX-512 figure needs instructions the package does not use now (its best kernel is AVX2), and vendoring either library is a lot of code for a step that is small unless the draws are cached.
- **Suggested action:** Defer. Revisit only if profiling shows selection as a visible share of calc_credible_intervals() after the joint selection above.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://github.com/intel/x86-simd-sort/releases/tag/v2.0 https://github.com/intel/x86-simd-sort/releases/tag/v4.0 https://github.com/intel/x86-simd-sort https://github.com/google/highway


<a id="random-numbers"></a>

### Uniform, normal and gamma random numbers

#### Compute sd[g] = sqrt(sigsqs[g]) once before the parallel loop and use mean + sd[g] * rng.gaussian(). Same operations on the same numbers, so the same bits and the same random stream. `random-numbers#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `ziggurat-normal`
- **Now:** prediction_intervals() (bart_summaries.cpp:73-76) calls rng.normal(mean, sigsqs[g]) for each of the 1000 draws per row, and Rng::normal takes std::sqrt(variance) every time, although there are only num_draws distinct variances for all rows.
- **Claimed gain:** Not quantified for this loop. uops.info measures one SQRTSD per 4.5 cycles (Skylake to Alder Lake-P) to about 8.5 cycles (Zen 2 to Zen 4), latency up to 13-21 cycles; that work is removed per draw. The gain for the whole call is smaller, since the quantiles and forest evaluation remain.
- **Trade-offs:** None for results: bit-identical. A few lines and num_draws doubles of memory. It becomes moot if the posterior-intervals problem replaces these Monte Carlo draws by quantiles of the normal mixture. Leaf draws need their square root, as each leaf has its own variance.
- **Suggested action:** Make the change and time calc_prediction_intervals with scripts/benchmark_versions.R; first check what the posterior-intervals research decides.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://uops.info/html-instr/SQRTSD_XMM_XMM.html

#### For prediction intervals only, fill a block of random words with a fixed number of interleaved xoshiro256++ streams (eight, whatever the vector width, as Randompack does) and turn them into uniforms and 256-strip ziggurat normals. Keep the scalar generator in the sampler. `random-numbers#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `xoshiro256pp`, `ziggurat-normal`
- **Now:** Uniforms and Boost ziggurat normals are drawn one at a time from a scalar xoshiro256++, also in prediction_intervals(), the one place in this problem that needs 1000 of each at once.
- **Claimed gain:** Vigna's page: xoshiro256++ 0.58 ns per 64 bits scalar, 0.090 ns with 16 vectorized instances (Zen 5, -march=native). Randompack: 1.4 ns per normal in fills of 4096 on a Core i5, against 8.9 for NumPy and 14.3 for the C++ library; it does not time Boost's ziggurat with xoshiro, which bartMachine uses. McFarland's variant alone: 8.93 against 10.09 ns (11.5%) in Java with the same engine. Not measured for bartMachine.
- **Trade-offs:** Seeded prediction intervals change (same distribution). New kernels must give the same bits with SSE2, NEON and AVX2, which integer xoshiro steps allow but must be tested. No use in the sampler: simdrng reports about 3 ns per call for its SIMD engine against 1 ns scalar. Boost was about as fast as Zest in another C++ benchmark, so most of any gain comes from filling, not from a new ziggurat. Moot if posterior-intervals drops the Monte Carlo draws.
- **Suggested action:** Defer. Reconsider only if prediction intervals keep their Monte Carlo draws and a profile shows that random numbers are a large share of the call; then prototype the block fill against the scalar code.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://arxiv.org/html/2605.05099v1 https://prng.di.unimi.it/ https://simdrng.readthedocs.io/en/latest/benchmarks.html https://arxiv.org/html/2405.19493v1 https://ar5iv.labs.arxiv.org/html/1810.04744 https://doi.org/10.1080/00949655.2015.1060234 https://arxiv.org/abs/1403.6870 https://pmc.ncbi.nlm.nih.gov/articles/PMC4812161/

#### Robustness, not speed: use one bundled log and exp in the random-number code, as Randompack does with OpenLibm, or correctly rounded versions from CORE-MATH (MIT). Alternatively, narrow the promise in the documentation. Also pin a few gaussian() and std_gamma() values in test_rng.cpp, which now pins only a uniform. `random-numbers#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `gamma-marsaglia-tsang`, `ziggurat-normal`
- **Now:** AGENTS.md:91 promises the same result for a seed on any compiler and platform, and bart_rng.h says nothing depends on the platform. But std_gamma's acceptance test uses the system std::log (and std::pow for shape < 1), and Boost's ziggurat uses the system exp in its wedge test. System math libraries may differ in the last bit, so a borderline proposal can be accepted on one platform and rejected on another, after which the streams differ.
- **Claimed gain:** None. Randompack reports bit-identical normals, exponentials and gammas (shape >= 1) on the Apple, Windows and Linux systems it tested after using OpenLibm in these rejection tests.
- **Trade-offs:** The distribution is right either way; only identity across platforms is at stake, and no actual difference was observed in this audit. Cost in speed should be small for these rare slow paths, but was not measured. Fixing only this is not enough: the Metropolis-Hastings step (bart_chain.cpp:366 and the ratios) and lower_truncated_gaussian also use the system log and exp. Boost's ziggurat would have to be copied (BSL-1.0) to replace its exp. Pinned values would also reveal a change in BH, which is compiled in from the installed version; the GitHub history shows only a header cleanup since 2016 for normal_distribution.hpp.
- **Suggested action:** Pin normal and gamma values in cpp_tests/test_rng.cpp on all CI platforms, and compare a long seeded fit across them. If they differ, bundle log and exp for the whole engine or soften the promise in AGENTS.md and bart_rng.h.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://arxiv.org/html/2605.05099v1 https://raw.githubusercontent.com/boostorg/random/develop/include/boost/random/normal_distribution.hpp https://core-math.gitlabpages.inria.fr/ https://raw.githubusercontent.com/JuliaMath/openlibm/master/LICENSE.md

- `fisher-yates`: no faster acceptable found. Trivial: one O(n) pass before a fit. Batched bounded integers (Brackett-Rozinsky and Lemire 2025) claim more than 2x for shuffling small to moderately large arrays, but the shuffle is a negligible share of a refit and the change would alter seeded permutations and folds.

<a id="special-functions"></a>

### Normal and chi-squared distribution functions

#### A normal_cdf kernel over an array in bart_kernels (scalar, vector, avx2): compute the rational approximations without branches, select by mask, and use one inlined vector exp (Cody-Waite reduction plus polynomial) with a correction for the rounding error of x*x/2. Values beyond about |x| = 7.7 are clamped to 1e-14 anyway, so the far-tail branch can go. Eigen's generic_fast_erfc<double> has this structure: a rational in x^2 for |x| <= 1, exp(-x^2)/x times a rational in 1/x^2 above. `special-functions#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `normal-cdf-cody`
- **Now:** Scalar Cody rational approximations with three branches and two std::exp calls for |x| > 0.674, called through ResponseScale::to_response for each record of a block and each kept draw (bart_forest.cpp:218-221) and for the in-sample sums (bart_chain.cpp:292-293).
- **Claimed gain:** Sources' claims, not measured here. Eigen MR 1732, double erfc at 1M elements: CPU time down 69% (SSE 4.2), 75% (AVX2+FMA), 83% (AVX512) against its previous scalar code. Laikov, double erf: 83 cycles for glibc, 27 scalar, 34 per vector of 4. The end-to-end gain of classification prediction is not quantified; the trees are also part of that time.
- **Trade-offs:** The same number within floating-point tolerance, but not the same last bits as now, so reference results change once. To give the same bits with SSE2, NEON and AVX2, all versions must use the same operations: no fused multiply-adds (or std::fma in all, which is slow without the instruction). Calling Eigen directly would not do: its instruction set is fixed at compile time (SSE2 in the CRAN build), pmadd may fuse on some platforms, and its exp would have to be checked. Eigen's code is MPL-2.0 and R's pnorm.c is GPL, so write it from the published approximation or port permissively licensed code (SLEEF, Arm). Eigen reports a maximum error of 7 ulps for erfc, which is worse than Cody's; check the accuracy in the lower tail down to 1e-14. A single record gains nothing.
- **Suggested action:** First profile predict() on a classification model to get the share of time in normal_cdf. If it is material, prototype the kernel, time it in cpp_tests/bench_kernels.cpp in the CRAN build (not -march=native), and test the bits across kernels and the error against R's pnorm.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://gitlab.com/libeigen/eigen/-/merge_requests/1732 https://gitlab.com/libeigen/eigen/-/merge_requests/1743 https://raw.githubusercontent.com/RcppCore/RcppEigen/master/inst/include/unsupported/Eigen/src/SpecialFunctions/SpecialFunctionsImpl.h https://arxiv.org/abs/2504.05068 https://arxiv.org/html/2504.05068v2 https://doi.org/10.1063/5.0351157 https://arxiv.org/abs/2001.09258 https://doi.org/10.1109/TPDS.2019.2960333

#### (a) One Halley step instead of three: convergence is cubic, so a relative error of about 1e-9 falls far below double precision after one step. (b) Without ties the scores depend only on the rank and the number of draws, so compute half of them once (they are antisymmetric) and reuse the table over the quantities; only tied ranks need a fresh evaluation. Alternatively AS241 (PPND16), a single rational approximation without refinement, as in R's qnorm. `special-functions#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `normal-quantile-rational`
- **Now:** rank_normalize calls normal_quantile_exact for every distinct draw, twice per quantity (bulk and folded). Each call does three Halley steps, each with std::erfc, std::exp and a division.
- **Claimed gain:** Not quantified for this change. By operation count (a) does a third of the erfc and exp calls and (b) removes nearly all after the first quantity. For scale, Boost's table gives 40 ns for a normal quantile and 87 ns for a normal CDF in Rmath 3.6.3. Sorting and the autocovariances remain.
- **Trade-offs:** A small gain, in the convergence diagnostics only, not in fitting or prediction. The sufficiency of one step is my derivation from the cubic order and the documented error, not a source's claim; test it against three steps over the range of ranks. Last bits may change. (b) adds a cache to pass between calls. For AS241, R's qnorm.c is GPL and must not be copied.
- **Suggested action:** Reduce the loop in normal_quantile_exact to one step after a test that the results agree to rounding; add the table only if a profile of the diagnostics shows it matters.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://www.boost.org/latest/libs/math/doc/html/math_toolkit/comparisons.html https://doi.org/10.2307/2347330 https://csg.sph.umich.edu/abecasis/gas_power_calculator/algorithm-as-241-the-percentage-points-of-the-normal-distribution.pdf

#### An exp compiled into the engine with fixed operations (part of the vector kernel of the first finding), or a correctly rounded one such as CORE-MATH's (MIT), so that probabilities do not depend on the C library or processor. `special-functions#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `normal-cdf-cody`, `normal-quantile-rational`
- **Now:** std::exp, std::log and std::erfc come from the platform's C library. On x86-64, glibc picks an FMA, FMA4, AVX or SSE2 version of exp at run time from the processor's features.
- **Claimed gain:** None: a robustness finding. CORE-MATH shows its timings only in a chart, which I could not read.
- **Trade-offs:** About reproducibility, not speed. That the variants of exp differ in last bits is inferred from the run-time selection, not measured. The same applies to every libm call of the sampler (std::log in the Metropolis-Hastings ratio, exp and log in bart_rng.cpp), so fixing the normal CDF alone does not make whole fits identical on all processors.
- **Suggested action:** Decide whether bit-identical results across processors should cover libm calls. If so, compare fits on one machine with glibc's FMA variants disabled (GLIBC_TUNABLES) to see whether results change.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://raw.githubusercontent.com/bminor/glibc/master/sysdeps/x86_64/fpu/multiarch/e_exp.c https://raw.githubusercontent.com/bminor/glibc/master/sysdeps/x86_64/fpu/multiarch/ifunc-avx-fma4.h https://core-math.gitlabpages.inria.fr/

- `chisq-quantile-newton`: no faster acceptable found. Trivial: one evaluation per model, microseconds. Gil, Segura and Temme's inversion and Boost's quantile exist, but nothing measurable can be gained.

<a id="split-candidates"></a>

### Candidate split rules of a node

#### (a) For a column with no_ties(j), the number of distinct values is the node's n, so no tabulation is needed. Draw index uniformly in 0..n-2 and take that record's value; if it is the node's maximum (right daughter empty after the partition) take the record at position n-1 instead. That is exactly uniform over the non-largest values with one uniform and O(1) work. A bit-identical alternative keeps the present order and replaces the mark scan by a plain maximum over the codes to get max_pos. (b) Leave the two counts out of the grow and prune ratios, since they cancel, so prune never recounts. `split-candidates#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `marked-distinct-count`
- **Now:** draw_split_value tabulates all distinct values of the node's records (random access into the codes and a mark array) whenever the count is not cached. propose_grow and propose_prune then add ln(num_split_values) and ln(effective_num_predictors) in the transition ratio and subtract the same terms in ln_structure_ratio_grow.
- **Claimed gain:** Not quantified. (a) replaces an O(node records) scan by O(1) per grow or change proposal on continuous predictors. The cancellation in (b) is documented in bartz's source.
- **Trade-offs:** The O(1) draw maps the random number to another value, so seeded results change between versions (still identical across threads and processors); the maximum-only variant does not change them. Dropping the cancelling terms changes the log ratio only by rounding. change_any_node still needs the counts in ln_subtree. The draw scheme is this review's derivation, not from a source; check it with the exact-posterior test in calibration/sbc_leafcount.
- **Suggested action:** Prototype the maximum-only variant first (same draws), time it at n = 500, 5,000 and 50,000 with the repository's keep rule, then decide on the O(1) draw.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://raw.githubusercontent.com/bartz-org/bartz/main/src/bartz/mcmcstep/_moves.py https://doi.org/10.48550/arXiv.2410.23244 https://arxiv.org/html/2410.23244v2

#### Stop the scan as soon as num_distinct equals a known upper bound: the column's number of distinct values in the training data, or the tighter count cached in the parent's slot. Nothing later in the scan can add a value, so the count, max_pos and the tabulated order are the same. `split-candidates#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `marked-distinct-count`
- **Now:** scan() always reads all records of the node, also for a binary or few-valued predictor whose values have all been seen after a few records.
- **Claimed gain:** Not quantified for trees. MySQL documents the same rule (stop once the wanted number of unique rows is found). For a balanced binary predictor the scan would end after a few records instead of n (own reasoning).
- **Trade-offs:** Bit-identical for a fixed seed. One more comparison each time a new value is found, none per repeated record. No gain if the node lacks one of the bounding values, or for continuous predictors.
- **Suggested action:** Add the bound to scan() and time data with dummies and integer predictors. Small change, existing tests in cpp_tests/test_data.cpp cover the result.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://dev.mysql.com/doc/refman/8.4/en/distinct-optimization.html

#### (a) Growability by existence: stop at the first predictor that can split the node, and remember it. (b) Draw the split predictor by rejection: draw from the nearest ancestor's known list (uniform, or with the prior weights), test only the drawn one with can_split and the constraints, and repeat; after a few failures build the full list as now. Both are exact, and the number of usable predictors cancels in the grow and prune ratios. `split-candidates#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `split-predictor-lists`
- **Now:** is_growable calls num_split_predictors(leaf) > 0, which builds the full list of usable predictors. Unless some predictor has no ties (every_pair_can_split_) and there are no interaction constraints, this happens for every new leaf and for both daughters of proposals: at least O(p) accesses to different columns each time. draw_split_predictor also needs the full list.
- **Claimed gain:** Not quantified. scikit-learn draws features without listing all usable ones and skips those known to be constant; bartz excludes only exhausted or blocked variables. Expected saving: from O(p) to about O(1) column checks per new node.
- **Trade-offs:** (a) keeps the draws bit-identical. (b) changes the use of random numbers, so seeded results differ between versions. Gains matter for p in the hundreds or more, (a) only for data where every predictor has ties or constraints are set. change_any_node still needs the full count.
- **Suggested action:** Do (a) first and time it on all-ties data with p = 100 and 1,000. Try (b) if the list still shows up in the profile at large p.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://raw.githubusercontent.com/scikit-learn/scikit-learn/main/sklearn/tree/_splitter.pyx https://raw.githubusercontent.com/bartz-org/bartz/main/src/bartz/mcmcstep/_moves.py

#### (a) 1- or 2-byte marks, cleared whenever the mark wraps around: the same algorithm in a quarter or half of the mark memory. (b) For nodes with many records per possible value, a bitmap of at most 8 KB: set bits without a branch, count with popcount, take the highest bit as the largest value, and select the drawn one by rank. Keep the mark array for nodes that are small relative to the column's distinct values, as ranger switches method on that ratio. `split-candidates#local-20261217.4`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `marked-distinct-count`
- **Now:** Marks are 4-byte integers indexed by rank, up to about 256 KB for 65,000 distinct values, plus an equally long int array of tabulated ranks.
- **Claimed gain:** Not quantified for this problem. Mula et al. claim AVX2 popcounts up to twice as fast as the dedicated instruction; the sparse-oblique-forest paper reports 1.2-1.5x from switching method by node size, for split finding, not distinct counts.
- **Trade-offs:** (a) is bit-identical. (b) orders candidates by value instead of appearance, so seeded results change, and needs a portable popcount since CRAN builds cannot assume the instruction. No benefit expected where the marks already fit in the L1 cache (a few thousand distinct values).
- **Suggested action:** Benchmark after the no-ties shortcut and the early stop, at n = 50,000-100,000 with many ties. Skip (b) if (a) already removes the cache misses.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://doi.org/10.1093/comjnl/bxx046 https://arxiv.org/abs/1611.07612 https://ar5iv.labs.arxiv.org/html/2009.12809 https://research.swtch.com/sparse https://raw.githubusercontent.com/imbs-hl/ranger/master/src/TreeRegression.cpp https://arxiv.org/html/2603.00326v1

#### Take the smallest and largest 16-bit code instead and look the two values up with distinct_value, and stop once the range of admissible cuts reaches the bounds that the ancestors' cuts on this predictor set (the whole grid if there are none). The range cannot grow past those bounds, so the result is the same. `split-candidates#local-20261217.5`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `uniform-cut-grid`
- **Now:** grid_range reads the 8-byte values of all the node's records to find the smallest and largest, with a missing-value test for each.
- **Claimed gain:** Not quantified. Codes take a quarter of the memory of doubles. dbarts (16-bit cut indices; about 30% faster runs near 10,000 observations together with its new SIMD) and bartz (1 byte) store predictors as grid indices.
- **Trade-offs:** Bit-identical. Only for num_cuts, which is off by default. Going further, to availability from ancestors alone as in bartz, would be O(depth) but allows cuts with an empty daughter: an estimator change, not proposed.
- **Suggested action:** Low priority; do it together with the early stop of SplitTabulator::scan.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://cran.r-project.org/web/packages/dbarts/news.html https://arxiv.org/html/2410.23244v2 https://raw.githubusercontent.com/bartz-org/bartz/main/src/bartz/mcmcstep/_moves.py

#### (a) Derive codes from the coded data: copy unchanged columns, permute the codes of permuted ones, and for a subset of records mark the ranks present and renumber them, O(n + distinct) per column without sorting. (b) For the first build, boost::sort::spreadsort::float_sort from BH, which is already a dependency. `split-candidates#local-20261217.6`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `rank-coding`
- **Now:** Every Predictors object sorts each column with std::sort and then finds every record's rank by binary search. Refits in bart_refits.cpp (folds, held-out splits, permuted covariates, column subsets) build new objects from the raw values although the full data are coded already.
- **Claimed gain:** (a) not quantified; O(n log n) becomes O(n) per column. (b) Boost's documentation says float_sort is roughly 2x faster than std::sort, best for N >= 10,000, and uses std::sort below 1,000. vqsort claims up to 20x over standard-library sorts but would be a new dependency.
- **Trade-offs:** Same codes and distinct values, so bit-identical. Coding is done once per model and is a small part of a fit; it matters mostly for many refits with large p. Boost's timings are from old hardware.
- **Suggested action:** Profile covariate tests and cross-validation at p = 1,000. Implement (a) if the constructor takes more than a few percent; (b) is then hardly needed.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://www.boost.org/doc/libs/1_66_0/libs/sort/index.html https://cran.r-project.org/package=BH https://doi.org/10.48550/arXiv.2205.05982 https://arxiv.org/abs/2205.05982


<a id="tree-ensemble-mcmc"></a>

### Posterior sampling for sums of trees

#### Keep the blind draw of the predictor, but choose the split value with probability proportional to its integrated likelihood. One pass over the node's records accumulates sum and count per rank (or per grid cut), and a running sum gives the likelihood of every cut. By my own derivation (not from a source), the grow ratio then contains the mean over the cuts of the likelihood ratio instead of the ratio of one random cut. The prune ratio contains the same mean with the opposite sign, and change needs the sums for the old and the new predictor. This is an ordinary Metropolis-Hastings step, so the posterior is unchanged, and for a given leaf and predictor the expected grow acceptance cannot be lower than with a blind cut (Jensen). With many distinct values, use num_cuts or a random subset of cuts (multiple-try Metropolis, with the current cut in the reverse set). `tree-ensemble-mcmc#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `mh-grow-prune-change`
- **Now:** Grow and change draw the predictor and the split value blindly from the prior, then make one pass to tabulate the node's split values and another to sum the responses of the two daughters for that single value.
- **Claimed gain:** Not quantified for this exact move. Sources for related methods: GS-BART reports a higher ESS rate than BART on a U-shape example, with 15 against 5000 sweeps (different split rules, all neighbours scored, importance weighting). Chang et al. prove multiple-try Metropolis can mix faster by up to the number of tries in model selection.
- **Trade-offs:** Each scored cut costs about two logarithms and an exponential, so scoring tens of thousands of distinct values could cost more than today's whole tree update; cap the cuts at roughly 32-255. Prune now needs a pass it can often skip today. Pozza & Zanella prove that serial multiproposal schemes are less efficient than single-proposal ones when every proposal costs a full evaluation; the case here rests on all cuts sharing one pass, which must be measured. It improves the choice of cut, not of predictor, so it may not help large p. Seeded results change, so it must be an option. Missing values need both directions handled. The sums need a fixed order to keep the bits identical.
- **Suggested action:** Prototype grow and prune first, behind an off-by-default option with num_cuts of about 100. Check it with calibration/stationarity/exact_check.R, then compare ESS per second of f(x) and sigma^2 with the default on r_pole, r_treemodel_high_p and Friedman data. Do it before the roadmap's 2.2.0 particle Gibbs item, as it is much cheaper to write and shares the per-cut scoring code with the planned grow-from-root warm start.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://arxiv.org/html/2509.07166 https://doi.org/10.48550/arXiv.2509.07166 https://arxiv.org/abs/2207.00689 https://doi.org/10.1080/01621459.2019.1585255 https://arxiv.org/abs/1711.07424 https://arxiv.org/abs/2410.23174

#### Ancillarity-sufficiency interweaving (Yu & Meng 2011). After the usual inverse-gamma draw, redraw the leaf scale with the standardized leaf values (leaf value / scale) held fixed, then rescale all leaf values and the running sum of fits. Given the standardized leaves, the fit is the scale times a known vector, so the update is one-dimensional and needs only two O(n) inner products of the response and the current fit, followed by a slice or Metropolis step. The application to BART is my derivation; no source was found that does it. `tree-ensemble-mcmc#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `bayesian-backfitting`
- **Now:** The leaf variance is fixed through k. The roadmap (2.2.0, Sampling the hyperparameters) plans to sample it with one inverse-gamma draw given the leaf values. The prototype mixed badly (R-hat 1.2-2.0, bulk ESS 6-24 of 1000), and the ideas listed are several draws per sweep or a joint update.
- **Claimed gain:** Not quantified for BART. In stochastic volatility models, Kastner & Fruehwirth-Schnatter report about 2% more time (2.31 s to 2.36 s per 1,000 iterations, T = 5000) and median inefficiency factors for sigma falling from 5440 to 56 and from 194 to 61 against the centred sampler.
- **Trade-offs:** Only relevant when the leaf variance is sampled, which itself changes the prior. Repeating the same inverse-gamma draw given the same leaf values cannot help, as those draws are conditionally independent given the leaves. Slow mixing that comes from the number of leaves or the tree structures would remain. The cost is one extra O(n) pass per sweep against num_trees passes. Rescaling must also cover the fit not yet added to the running sum.
- **Suggested action:** Add it to the two 'sample the leaf variance' items of ROADMAP.md 2.2.0 as the first thing to try for the mixing, in place of 'several draws per sweep'. Measure bulk ESS and R-hat of the leaf variance on the datasets of calibration/investigate_smooth_signals, and check the exact posterior.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://doi.org/10.1198/jcgs.2011.203main https://api.crossref.org/works/10.1198/jcgs.2011.203main https://doi.org/10.1016/j.csda.2013.01.002 https://arxiv.org/abs/1706.05280 https://ar5iv.labs.arxiv.org/html/1706.05280

#### For that roadmap item: run one short grow-from-root (XBART) pass and start every chain from a different one of its forests, as He & Hahn do (25 forests after 15 discarded sweeps, 25 chains of 100 sweeps). Score the cuts with per-node histograms of binned predictors, the step that brought the largest late gain in faststochtree, rather than with presorted columns. `tree-ensemble-mcmc#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `prior-forest-start`
- **Now:** Chains start from stumps, or optionally from prior draws (dispersed_starts), and each runs a 250-sweep burn-in, which the repository's studies found far too short on r_pole and r_treemodel_high_p. A grow-from-root warm start is already planned for 2.2.0.
- **Claimed gain:** He & Hahn, n = 10,000, against BART with 1,000 burn-in and 2,500 draws: per-chain time 1.2-3.9 s instead of 40-131 s, or 32-102 s when all 25 chains run one after another; coverage of 95% intervals for f 0.87-0.99 instead of 0.73-0.84. faststochtree (n = 50,000, p = 50): histograms cut its grow-from-root run from about 2 min to 28 s.
- **Trade-offs:** Exact only as a starting point followed by ordinary MCMC. With no or little burn-in the draws still depend on the start, so part of the reported coverage comes from pooling different starts, and the intervals are wider than BART's. Tan et al. (2026 revision) find that starting from a fitted XGBoost ensemble raises R-hat, which they attribute to chains stuck around different modes. The repository found that stochtree's own warm start changes its RMSE by under 3%. All chains depend on the shared first pass, which would have to be deterministic for a seed and any number of threads.
- **Suggested action:** No new item. In ROADMAP.md 2.2.0 'Warm start / grow-from-root', add: a different forest for every chain, histogram scoring, and an acceptance test on ESS per second and coverage rather than on RMSE alone.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://doi.org/10.1080/01621459.2021.1942012 https://ar5iv.labs.arxiv.org/html/2002.03375 https://andrewherren.github.io/posts/2026-04-23-bart-laptop/ https://arxiv.org/html/2406.19958v2 https://doi.org/10.48550/arXiv.2406.19958 https://arxiv.org/abs/2002.03375

#### Annealed burn-in: divide the log-likelihood part of the tree step's ratio by a temperature that falls linearly from about 3 to 1 and reaches 1 before the last part of the burn-in. Kept draws come only from the unmodified sampler, so its stationary distribution is unchanged. `tree-ensemble-mcmc#local-20261217.4`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `bayesian-backfitting`, `mh-grow-prune-change`
- **Now:** All burn-in sweeps target the posterior itself, with the likelihood ratio of every tree step at full strength. At 250 sweeps several datasets are still burning in.
- **Claimed gain:** Not quantified in what was read. Tan et al. report that a linear schedule from 3 to 1 gave the best R-hat of the temperatures tried (six datasets, n from 200 to 10,000, 8 chains) and that higher temperatures brought interval coverage closer to nominal.
- **Trade-offs:** The paper's schedule ran over all iterations; a burn-in-only version is my adaptation and is untested. The default temperature often gave the best RMSE in the same study. Keeping a temperature above 1 for the kept draws would change the posterior and is not proposed. Exact parallel or simulated tempering was found only for single-tree or other tree models, with no cost-benefit figures for BART, and would use cores that now run chains. Costs nothing per sweep, but seeded results change.
- **Suggested action:** Add it as an arm to the ROADMAP.md 2.2.0 study 'A data-based default for num_burn_in', on r_pole, r_treemodel_high_p, sim-highdim and sim-friedman; it is a few lines in sample_tree.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://arxiv.org/html/2406.19958v2 https://doi.org/10.48550/arXiv.2406.19958

#### After drawing the latent responses, add marginal data augmentation moves as in Zens, Fruehwirth-Schnatter & Wagner: a common shift of the latent responses (truncated so that no sign changes) and a common rescaling, each paired with the matching change of the leaf values. Both are O(n) per sweep. For trees the shift can be absorbed by the leaves of one tree; that adaptation is mine. `tree-ensemble-mcmc#local-20261217.5`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `bayesian-backfitting`
- **Now:** Classification uses plain Albert-Chib augmentation: latent responses given the trees, then the trees given the latent responses. This scheme is known to mix slowly when one class is rare.
- **Claimed gain:** Not quantified for probit or BART. The text read shows gains for logit graphically (n = 10,000 with two successes), and inefficiency factors falling from about 96 to about 45 in a binary state space model.
- **Trade-offs:** Expected to matter only for very imbalanced classes: in balanced data the interval allowed for the shift shrinks at about the rate 1/n, so the move does almost nothing. The probit formulas and results are in an appendix that could not be read. None of the sources treats BART. Two more random draws per sweep would change seeded results.
- **Suggested action:** First measure whether there is a problem: R-hat and ESS of the mean latent fit on a classification task with 1% and 0.1% positives. Only prototype the moves if mixing is clearly worse there than in balanced data.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://doi.org/10.1080/01621459.2023.2259030 https://arxiv.org/abs/2011.06898 https://ar5iv.labs.arxiv.org/html/2011.06898


<a id="truncated-normal"></a>

### One-sided truncated normal draws

#### For 0 <= a < a0, propose |Z| with Z from the existing ziggurat normal and accept if |Z| >= a (half-normal rejection). Keep the exponential proposal for a >= a0. It is exact: |Z| given |Z| >= a is the normal truncated to [a, inf). Its acceptance is 2(1 - Phi(a)), by our arithmetic 1 at a = 0, about 0.65 at 0.45 and about 0.52 at 0.65, always twice that of plain normal rejection, which truncnorm uses up to a = 0.45 and Chopin's experiments with Devroye's method up to 0.65. `truncated-normal#local-20261217.1`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `truncated-normal-rejection`
- **Now:** For every a >= 0: Robert's shifted exponential with the optimal rate. Each call takes one sqrt, and each proposal two uniforms, one log and one exp. Acceptance is 0.760 at a = 0, 0.826 at 0.5 and 0.876 at 1 (Robert's Table 2.1).
- **Claimed gain:** not quantified by any source for this exact change. The reason to expect a gain is that most proposals need one generator call and a comparison, with no sqrt, log or exp. Only records with a small a >= 0 gain, so the effect on a whole fit is probably small.
- **Trade-offs:** Same posterior and still independent of threads and instruction set, but classification draws for a given seed change. Adds one branch per record, which can be mispredicted. The best a0 depends on the cost of normals against exponentials, so it must be measured, and it falls if the exponential branch becomes cheaper (see the finding on ziggurat exponentials). No source read benchmarks a one-sided half-normal proposal; truncnorm uses it only for intervals with two finite bounds.
- **Suggested action:** Write it from the formula, not from GPL code. Time ns per draw on a grid of a from 0 to 2 to choose a0, then time a classification fit with the ABBA keep rule of FINISHED.md. Extend the KS test in cpp_tests/test_rng.cpp to values on both sides of a0, and note the changed draws in NEWS.md. The planned AFT censoring step in ROADMAP.md would use the same function.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://raw.githubusercontent.com/olafmersmann/truncnorm/master/src/rtruncnorm.c https://ar5iv.labs.arxiv.org/html/0907.4010 https://doi.org/10.1007/BF00143942 https://ar5iv.labs.arxiv.org/html/1201.6140 https://doi.org/10.1007/s11222-009-9168-1 https://arxiv.org/abs/0907.4010 https://arxiv.org/abs/1201.6140

#### Use Boost's ziggurat exponential (boost::random::exponential_distribution, from the package BH that bartMachine already links to) twice: x = a + E1/lambda, accepted if 2*E2 >= (x - lambda)^2. This is the same accept-reject rule on the log scale, so it is exact and keeps Robert's acceptance rate. Boost's own normal generator samples its tail in this way to avoid calling exp(). An alternative for large a is the Rayleigh proposal of Marsaglia (1964) and Botev and L'Ecuyer (2017): y = a^2/2 + E, accepted if U^2 * y <= a^2/2, returning sqrt(2y). It needs no rate, but it accepts less often near 0. `truncated-normal#local-20261217.2`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `truncated-normal-rejection`
- **Now:** The exponential proposal is a - log(U)/lambda, and it is accepted by comparing a uniform with exp(-(x - lambda)^2 / 2): one log and one exp per proposal.
- **Claimed gain:** 3.9x to 4.8x for drawing an exponential with Boost's ziggurat against Boost's former generator, as measured by the author of the patch in 2016 on Sandy Bridge and Haswell. Not quantified for the truncated normal. For the Rayleigh alternative, a paper that cites Botev and L'Ecuyer says that it is faster than other proposals, without numbers.
- **Trade-offs:** Same distribution and no new dependency, but classification draws for a given seed change. The ziggurat calls exp() only in its wedges, so it depends less on the platform's math library than log() and exp() on every proposal. Boost's tables add some kB to the cache. Only records with a >= 0 gain, so the effect on a whole fit is probably small and has to be measured. The Boost headers read were version 1.87, while BH on CRAN is now 1.93. The full text of Botev and L'Ecuyer could not be opened.
- **Suggested action:** Try it together with the half-normal branch, since the best a0 depends on both. Compare three versions of the tail branch (current, two ziggurat exponentials, Rayleigh) at a = 0.5, 1, 2, 3 and 5 with the xoshiro256++ generator, and keep the fastest only if a classification fit gains by the ABBA rule.
- Applies at bartMachine's sizes: yes; keeps the results' distribution: yes; confidence: medium
- **Sources:** https://www.boost.org/doc/libs/1_87_0/boost/random/exponential_distribution.hpp https://www.boost.org/doc/libs/1_87_0/boost/random/normal_distribution.hpp https://listarchives.boost.org/boost-bugs/2016/03/44698.php https://cran.r-project.org/package=BH https://ar5iv.labs.arxiv.org/html/0907.4010 https://doi.org/10.1007/BF00143942 https://arxiv.org/html/2009.06383.pdf https://api.crossref.org/works/10.4108/eai.25-10-2016.2266879 https://arxiv.org/abs/0907.4010

#### Chopin's (2011) table method for a in about [-2, a_max]: vertical rectangles of equal area, with an integer table that maps a to its first rectangle. Plain rejection stays for a < -2, and an exponential proposal for the far tail. It is exact and made for a truncation point that changes at every call, which is bartMachine's case. `truncated-normal#local-20261217.3`

- **Decision:** investigate (approved), planned for v2.2.0. On the roadmap; measure first
- **For:** `truncated-normal-rejection`
- **Now:** Plain ziggurat normal rejection for a < 0 and Robert's exponential rejection for a >= 0.
- **Claimed gain:** Up to 2x against the Geweke-Robert sampler and up to 3x against Devroye's method and inversion (Chopin's own timings in C with GSL on a 2.8 GHz desktop).
- **Trade-offs:** About 162 kB of double-precision tables at the recommended 4000 regions, more than a typical L1 data cache, which would compete with the sampler's own data. Chopin's baseline used GSL's generators, so the advantage over xoshiro256++ with a ziggurat normal may be smaller or absent. It is far more code than the other two findings. The C++ implementation found (vincmazet/rtnorm) is GPL-2.0 and cannot be copied, so it would have to be written from the paper. Classification draws for a given seed change.
- **Suggested action:** Defer. Consider it only if a profile of a classification fit, after the two simpler changes, still shows the latent draws as a noticeable share of the time.
- Applies at bartMachine's sizes: unknown; keeps the results' distribution: yes; confidence: low
- **Sources:** https://ar5iv.labs.arxiv.org/html/1201.6140 https://arxiv.org/abs/1201.6140 https://doi.org/10.1007/s11222-009-9168-1 https://github.com/vincmazet/rtnorm


## Drift checks

### 1. Comparator versions
- Unpinned (run `--snapshot` after review): generics `0.1.4`, jsonlite `2.1.0`

### 2. Kernel drift since each row's `reviewed` date
- **Row A** (Sampling the trees (Markov chain Monte Carlo)), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row B** (Work per node and per record in a sweep), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row C** (Random draws and special functions), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row D** (Prediction from the kept trees), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row E** (Posterior summaries and intervals), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row F** (Convergence diagnostics), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row G** (Least squares for the variance prior), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row H** (Tuning, variable selection and tests by refitting), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row I** (Threads), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`
- **Row J** (Encoding of the predictors), reviewed 2026-12-17: 1 commit(s)
  - `80bd947c 2026-12-27 The R package's folder is R/ instead of bartMachine/, and every reference to it`

#### Rows past the maximum review age (180 days)
_None._

### 3. Roadmap
_Every finding has a decision, and every one the roadmap cites exists._

### 4. Algorithm inventory
`metadata/algorithms/algorithm_inventory.csv`: 94 entries, 51 references.
#### Source files neither inventoried nor exempt
- `R/R/bart_package_bcf.R`
- `R/R/bart_package_causal.R`
- `R/R/bart_package_count.R`
- `R/R/bart_package_heteroskedasticity.R`
- `R/R/bart_package_hurdle.R`
- `R/R/bart_package_independence.R`
- `R/R/bart_package_mcp.R`
- `R/R/bart_package_model_file.R`
- `R/R/bart_package_model_file_additions.R`
- `R/R/bart_package_multiclass.R`
- `R/R/bart_package_ordinal.R`
- `R/R/bart_package_quantile.R`
- `R/R/bart_package_response_transform.R`
- `R/R/bart_package_sampler_additions.R`
- `R/R/bart_package_soft_splits.R`
- `R/R/bart_package_survival.R`
- `R/R/bart_package_tidy.R`
- `R/R/bart_package_wrappers.R`
- `R/src/bart_augment.cpp`
- `R/src/bart_augment.h`
- `R/src/bart_dpm.cpp`
- `R/src/bart_dpm.h`
- `R/src/bart_elementary.h`
- `R/src/bart_gpu.cpp`
- `R/src/bart_gpu.h`
- `R/src/bart_gpu_api.h`
- `R/src/bart_heteroskedasticity.cpp`
- `R/src/bart_heteroskedasticity.h`
- `R/src/bart_independence.cpp`
- `R/src/bart_independence.h`
- `R/src/bart_least_squares.h`
- `R/src/bart_log_linear.cpp`
- `R/src/bart_log_linear.h`
- `R/src/bart_model_file.cpp`
- `R/src/bart_model_file.h`
- `R/src/bart_multiclass.cpp`
- `R/src/bart_multiclass.h`
- `R/src/bart_multinomial.cpp`
- `R/src/bart_multinomial.h`
- `R/src/bart_ordinal.cpp`
- `R/src/bart_ordinal.h`
- `R/src/bart_quantile.cpp`
- `R/src/bart_quantile.h`
- `R/src/bart_soft.cpp`
- `R/src/bart_soft.h`
- `R/src/bart_wrappers.cpp`
- `R/src/bart_wrappers.h`
- `R/src/bartmachine_build_flags.h`
- `R/src/unity_01.cpp`
- `R/src/unity_02.cpp`
- `R/src/unity_03.cpp`
#### Entries whose symbol is no longer in its file
- line 67: `R/src/bart_math.cpp` `pnorm_cody`
#### Entries with no reference URL
- line 45: `R/src/bart_forest.cpp` `forest_of_mean`
