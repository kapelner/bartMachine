# Step 4, fixed before any fit of the prototype on these data: is a sampled number of trees worth an option?

Written 2027-01-02, after step 1b (`results/sizes.txt`) and before any run of `study.R`. Only the exact check of the sampler had been started.

**Data.** The 46 problems of step 1b (35 real, 11 simulated), replicates 13 to 24: new data and new splits. Regression, constant variance, the default sparse prior, k = 2; 4 chains, 1,000 draws in all.

**Arms.** `t50`, `t100`, `t200`: fixed numbers of trees, burn-in 250. `cv`: 50 or 200 trees by 5-fold cross-validation (bartMachineCV's axis; one chain per fold). `size`: the prototype, at most 200 trees, theta ~ Beta(1, 5), starting with 34,
1 stump move per tree, 10 partner and 10 graft moves per iteration, M held for half of the burn-in. `size_long`, `t50_long`, `t200_long`: burn-in 1,000, as M may need it. Every arm has a seed of its own.

**Measures.** Log ratio of the error (RMSE of f, or of y for real data) to that of another arm, averaged over replicates and then over data sets; the SE is over data sets. Coverage and interval scores of y and f; CPU seconds of the fit;
R-hat (split chains) and effective sample size of M; the posterior mean of M; failed and non-finite fits.

**An option is recommended only if all hold**, for `size` or for `size_long` (compared with the fixed arms of the same burn-in):

1. *As accurate as 200 trees*: error against `t200` at most +1% at mean + 2 SE, on the real and on the simulated data.
2. *More than a cheaper number*: on the real and on the simulated data, no fixed arm that takes no more CPU time (geometric mean) has a lower mean error. The best known alternative costs nothing to build: another value of `num_trees`.
3. *Worth it*: either at most half of the CPU time of `t200`, or better than `t200` by more than 2 SE on the real data.
4. *Honest*: coverage of y and of f at most 1 point below that of `t200`, and the interval scores of y and f at most 1% worse on average.
5. *Safe*: at most 2 of the 46 data sets lose more than 5% to `t200` beyond 2 SE of their replicates (real data: corrected for repeated splits).

M itself is fit to be shown to a user only if its R-hat is below 1.05 in at least 75% of the fits. `cv` is reported beside it, and its time; being cheaper than `cv` is not enough, as always 200 trees is cheaper than `cv` too.
