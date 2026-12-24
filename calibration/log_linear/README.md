# Log-linear BART (Murray 2021): checks of the multinomial logistic, Poisson and negative binomial models

The models: `multiclass_method = "logit"` and `bart_machine_count()`; engine `bartMachine/src/bart_log_linear.{h,cpp}` on the rate leaves of
`bart_chain.{h,cpp}`. Reference: Murray, J. S. (2021), JASA 116, 756-769 (arXiv:1701.01503).

| Script | Question |
|---|---|
| `exact_check_log_linear.R LIB [RUNS] [DRAWS]` | Does the sampler draw from the exact posterior? One tree on 6 records with every tree enumerated; two trees whose product is the rate; three classes with a tree each. The exact side integrates numerically and shares no code or formula with the engine |
| `prior_shape.R` | How far is the log-gamma leaf prior from Murray's mixture? Needs no package |
| `compare_multiclass.R CSV ... [--reference=mnpi]` | Paired differences between the multiclass methods, with standard errors, from the rows of `calibration/study_multiclass.R` |
| `recovery_counts.R LIB` | Do the count models recover known rates, with calibrated intervals? |

Run them through `scripts/dev/compute_slot.sh`; results go to the git-ignored `calibration/investigate_log_linear/`.

## The leaf prior: log-gamma, not Murray's mixture

Both are conjugate and have the same mean 0 and variance `sd^2 / m` of a leaf value (proposition 4.1: `trigamma(shape) = sd^2 / m`, `rate = exp(digamma(shape))`,
solved exactly). Murray's prior, the even mixture of the gamma distribution and that of its reciprocal, is symmetric on the log scale; the gamma alone is not. But the
trees add up: the skewness of log f(x) is about -sd / m. `prior_shape.R`:

| sd of log f | trees | skewness of log f, log-gamma | total variation, log-gamma to mixture |
|---|---|---|---|
| 2.475 (the default of `"logit"`) | 1 | -1.60 | 0.18 |
| 2.475 | 5 | -0.46 | 0.057 |
| 2.475 | 10 | -0.24 | 0.030 |
| 2.475 | 50 (the default) | -0.05 | 0.006 |
| 2.475 | 200 | -0.01 | 0.002 |

At the default 50 trees the priors of f(x) are the same for practical purposes, and in the multinomial model the skewness also cancels in every log odds, a difference of two
independent forests with the same prior. The mixture would cost a Bessel function of real order per leaf and proposal and a generalized inverse Gaussian draw per leaf, both with the
same bits on every platform. With fewer than about 10 trees the asymmetry shows, as Murray says (section 4.1).
