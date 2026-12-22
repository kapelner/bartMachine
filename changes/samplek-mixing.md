# k mixes 4 to 12 times better in binary classification, whose models keep 1,500 draws by default

## NEWS: Changes in results
* Binary classification with `sample_k = TRUE` (the default there): `k` now also moves together with all leaf values, and so does the level of the
  fits, with the latent responses integrated out. The posterior is the same, but its draws are less autocorrelated: 4 to 12 times as many effective draws of
  `k`, and with about 7% positives 1.6 to 2.4 times as many of f(x). Seeded results change for these models, for binary responses in
  `bart_machine_causal()` and its propensity scores, and for the survival, competing risks, recurrent event and hurdle models.
* `num_samples = NULL`, the new default of `bartMachine()` and `build_bart_machine()`, means 1,500 draws for binary classification with a sampled `k`
  and 1,000, as before, for every other model. With 1,500 draws f(x) has about as many effective draws as 2.2.0's 1,000 with a fixed `k` had; a
  longer burn-in did not have that effect. These models take about a quarter more time and half more memory; `num_samples = 1000` gives the
  former number. The models built on several fits (causal effects, survival, competing risks, recurrent events, hurdle) keep 1,000 draws. In the
  other languages the default of this option is 0, which means the same.

## FINISHED: 2.3.0
- [x] **A better-mixing update of k** for probit models (`Chain::move_level_and_scale()` in `bart_chain.cpp`), after the inverse gamma draw: shifts of all leaf values
      and joint scalings of the leaf values and their standard deviation, with the latent responses integrated out. The slice sampling steps use the
      likelihood of the fits in 64 bins per class; one Metropolis-Hastings step with all records corrects for that. Not used in models with additions to the
      sampler or multinomial models, whose likelihood is another. Bulk ESS with 4 x 250 draws, sim-friedman, 200 trees, `sparse = TRUE` (20 and 10
      paired replicates; no change in the RMSE or the coverage of P(y = 1 | x) beyond its standard error):

      | | ESS of k | R-hat of k | ESS of f(x) | 2.2.0's | with 1,500 draws |
      |---|---|---|---|---|---|
      | balanced, n 250 | 9 -> 100 | 1.52 -> 1.05 | 270 -> 336 | 444 | 460 |
      | 7% positives, n 250 | 7 -> 83 | 1.78 -> 1.05 | 68 -> 161 | 216 | 228 |
      | balanced, n 1000 | 8 -> 32 | 1.59 -> 1.13 | 162 -> 169 | 203 | 212 |
      | 7% positives, n 1000 | 7 -> 28 | 1.79 -> 1.16 | 63 -> 103 | 128 | 145 |

      (The last column has 20 and 12 replicates.) With 10,000 records it takes 13% (50 trees) to 19% (200) more time.
    - Exact: two new cases of `calibration/stationarity/exact_check.R` ("probit with a sampled k"), and in long chains the mean of log(k) is that of the old sampler (n 300
      and 20 trees: 0.757 and 0.755, standard errors 0.001 and 0.003; n 1,000 and 5 trees: 0.923 both; n 10,000 and 3 trees: 0.974 and 0.965, 0.013 and 0.017).
    - With 50,000 records and 50 trees the old sampler was stuck: k stayed near 3.35 for 3,000 iterations, or near 4.0 if started there by the new move, which takes both to about 4.1.
    - 2.2.0's interweaving scaled the leaf values given the latent responses, which hold the fits where they are: ESS of k 25 and 12 at n 250, against 95 and 36 with
      them integrated out (8 replicates).
    - Tried and dropped: keeping the best-informed directions of the leaf values (the level, the response) or the mean of f fixed while scaling (no better), and all steps with
      the likelihood of all records (138% more time with 10,000 records and 50 trees).
- [x] **The default length for binary classification with a sampled k: 1,500 draws** (`num_samples_of()` in `bart_options.h`). Burn-ins of 500 and 1,000 did not raise the ESS of
      f(x) (7% positives, n 250: 145 and 124, against 149 with 250). Scripts and results: `calibration/investigate_samplek_mixing/` (local).

## ROADMAP
- Remove "Mixing of k with `sample_k = TRUE` (the default for binary classification)": both items are done here.
- The numbers of classification fits in the R vignette and in `bindings/vignette` change: rebuild them (and the copy under docs/articles) with the next vignette build.
