# Step 1b, fixed before any result: is there something to gain from choosing the number of trees?

Written 2027-01-02, after `replay_cv_grid.R` (old runs, 50 and 200 trees, no sparse prior) and before any fit of `sizes.R`.

**Fits.** 11 simulated problems and the 35 data sets of OpenML-CTR23, 12 replicates (new data, or a random 80/20 split). Number of trees 10, 25, 50, 100, 200, all else bartMachine's default (k 2, sparse prior, 250 burn-in),
4 chains and 1,000 draws for the final model, one chain for each of 5 folds. Error: RMSE of f (simulated), RMSE of y (real).

**Ways to choose** the number of trees, each against always 50 (today's default), by the mean over data sets of the mean log error ratio, standard error over data sets, simulated and real apart:

- always 10, 25, 100, 200;
- cross-validated over 50 and 200 (bartMachineCV's default axis), and over all five;
- the best in hindsight in the same replicate. It picks the winner by the error it is then judged on, so it is too good: an upper bound only;
- the *fair hindsight*: the size with the smallest mean log error on the other 11 replicates of the data set. This is what knowing the right size of a data set is worth.

**Go on to a prototype if** on the real or on the simulated data at least one holds:

1. fair hindsight is better than always 50 by at least 1% and by more than 2 standard errors;
2. cross-validation over the five sizes is better than always 50 by at least 1% and by more than 2 standard errors;
3. on at least 10% of the data sets fair hindsight is better than always 50 by more than 5% and by more than 2 standard errors (over replicates, with the variance of repeated splits corrected after Nadeau and Bengio for real data).

Otherwise stop here. Coverage, interval score and time are reported, and do not decide. Failed and non-finite fits are counted; a data set with any is left out of no table without being named.
