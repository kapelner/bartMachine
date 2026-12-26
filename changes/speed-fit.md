# Faster fits with the sparse prior and with a sampled k

## NEWS: Other
* Fits with `sparse = TRUE` (the default) on many predictors and few rows, and binary classifications with a sampled `k` (their default), are faster, with the same results bit for bit: on one core a regression of 400 rows and 1,000 predictors takes about a third less time, and a classification of 546 rows and 9 predictors about a tenth less.

## FINISHED: 2.3.0
- [x] Why fits are slower than in 2.2.0, and what of it could be avoided. Seeded fits of 2.2.0 and 2.3.0 with equal settings are identical except where `k` is sampled. The new defaults are the cause: on 400 x 1,000 the draw of the split probabilities (`Chain::sample_split_probabilities()`, a gamma number, two logarithms and three exponentials per predictor and iteration) is all of the added work, and for classification the joint move of `k` and the leaf values (`Chain::move_level_and_scale()`, commit a170e8b8). Code run with equal, old settings executes 1 to 5% more instructions, on 405 rows and 17 predictors nearly all in writing the compact trees (`encode_forest()`). The logarithms and exponentials are now computed by the vector kernels, and the slice steps of the move no longer evaluate the likelihood again where the step before ended. `scripts/dev/bit_identity_fits.R` now has fits with the sparse prior and a sampled `k`, which it did not cover.
