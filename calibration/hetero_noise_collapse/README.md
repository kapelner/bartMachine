# Why the noise estimate of heteroskedastic models can shrink to almost 0

**Many equal responses are the cause, and the small s(x) is what the model's posterior says, not an error of the sampler.** A normal density has no upper limit where f fits equal responses exactly, and the prior of the variance
forest hardly holds s(x) back. By the rules fixed beforehand (header of `analyze.R`, commit e128093f, before any result) no other prior, no floor and no warning is recommended: **document it**, and point to the count, hurdle and ordinal models.
Looked at afterwards, a floor of 0.01 sigma_0 has a better case than that verdict says (below).

15,407 fits, none failed or non-finite, on 80 problems with 20 replicates: 19 simulations at n = 250 and 1000, 42 real data sets. GitHub run 52850252226 at af0556ec (this branch at 67a02dfd, merged with `variance-prior-sd`, with
`floor_prototype.patch` applied); r_baseballsalary ran on another machine, as its server gives GitHub a page instead of the data. `analyze.R` changed once after the results: the table of
the better suited models, which no rule uses, compared the wrong replicates where a model applies to some only. Tables: `results.txt`; what was looked at after them: `results_after.txt`.
"Collapsed": a held-out row whose s(x) is below sd(y) / 1000 in most draws; a fit with at least 1% such rows.

## The cause
- **Exact check** (`exact.R`): a group of n equal responses that every tree separates. Then log(s^2 / sigma_0^2) has the posterior mean -m (digamma(c + n / 2) - log c), c = m / d^2. With m = 50, d = 1.5 and n = 100 this is -58.59 with sd 0.83,
  s = 2e-13 sigma_0; all four chains give -58.58 or -58.59, sd 0.83 or 0.84. It agrees in the 8 cases with s above 1e-16. With 200 and 600 equal responses the exact s (3e-19, 1e-29) is below the rounding of f; the chains stay higher and wander.
- **The prior sets the depth**: with 100 equal responses s / sigma_0 is 2e-13 at the default, 2e-5 at a prior sd of 0.75, 0.12 at 0.3; 4e-4 with 5 variance trees, 0.09 with one.
- **It goes on**: with a burn-in of 2500 instead of 250, 53% instead of 33% of the held-out rows of the 14 collapsing problems have collapsed. Short chains only begin it.
- **Ties alone are not enough; f must fit them exactly.** The same latent response never collapsed when continuous or rounded (up to 49% equal responses, 4 values). It did with zeros throughout a region, censoring at 0, few counts, or 80% (long chains) to 95% zeros placed at random.

## The two reports
- **solar_flare** (83% zeros): reproduced, in 17 of 20 splits; 4.3 (0.7)% of the rows, in all four chains and with other seeds, more in long chains. The training rows with the same predictors are all 0. The mean log density is below -10 per row in 8 of 20
  splits (12 in long chains). Half of the rows without density are not collapsed at all: counts of 3 to 5 where s is 0.2. The constant variance has such rows too (0.34% against 0.88%, difference 0.55 (0.13)).
- **r_wine_red**: rare at the default length (2 of 20 splits), 14 of 20 with a burn-in of 2500.
- Of the other 40 real data sets only auction_verification meets the definition, without ties: its s(x) stays at 1e-4 sd(y) in long chains and the density is good, so this looks like truly tiny noise. (Its RMSE is 3.1 times the constant model's, with a floor too: another problem.)

## What it costs
| against the constant variance | RMSE | CRPS | 95% coverage |
|---|---|---|---|
| 14 collapsing problems | 1.243 (0.108) | 1.396 (0.346) | 95.4 (0.9) |
| solar_flare | 0.965 (0.009) | 0.808 (0.008) | 93.5 (0.3) |
| r_wine_red | 1.003 (0.002) | 0.983 (0.003) | 94.8 (0.2) |

- On the two real data sets only the log density of single rows suffers; the other scores are as good as or better than the constant model's.
- **The mean can suffer too** (simulations). Trees with a leaf reaching into the collapsed region can no longer move, as its rows weigh 1 / s^2: with 60% zeros in a region and n = 1000 the RMSE is 1.30 (0.04) times the constant model's, with 60% censored
  1.88 (0.03). `frozen.R`: the median R-hat of f outside of the region is 1.8 to 2.7 after a burn-in of 2500 or 20000. This part is a chain that does not converge. (The constant model's is 1.4 to 1.8 there, so these data are hard for it too.)
- **Some intervals become huge** (simulations): in 83 of 1,600 default fits (170 of the long ones) the intervals are on average over 5 times as wide as the constant model's or the CRPS over twice its; the widest mean width is 2e5 sd(y), in long chains 3e9.
  Among real data this holds for one fit, of auction_verification, which has no such widths. s(x) is huge in a few draws, at rows anywhere, training rows included (`explosion.R`). My guess, not traced: the trees' products cancel only where many rows require it.

## Remedies
| 14 collapsing problems, against the default | rows without density, % | RMSE | CRPS | cell score | verdict |
|---|---|---|---|---|---|
| default | 1.38 (0.44) | 1 | 1 | 0 | |
| prior sd 1 | 0.99 (0.38) | 0.973 (0.009) | 0.674 (0.136) | -13.4 (7.6) | fails a, b, c |
| prior sd 0.75 | 0.83 (0.36) | 0.946 (0.017) | 0.638 (0.149) | -27.6 (11.3) | fails a, b, c |
| 5 variance trees | 0.61 (0.24) | 0.949 (0.018) | 1.009 (0.265) | -8.7 (5.7) | fails a, b |
| floor 0.01 | 1.22 (0.41) | 0.982 (0.014) | 0.627 (0.155) | -3.8 (3.3) | fails a, b |
| floor 0.03 | 0.98 (0.36) | 0.980 (0.014) | 0.630 (0.156) | -15.2 (5.7) | fails a, b |
| floor 0.1 | 0.62 (0.29) | 0.964 (0.014) | 0.652 (0.161) | -59.2 (11.0) | fails a, b, c |

- **Criterion a was a poor one**: it asks for 90% fewer rows without density, but the constant model itself leaves 0.41 (0.21)%. They come from the normal shape as well as from the collapse.
- **The floor of 0.01, seen afterwards**: on the 66 other problems nothing changes (CRPS 1.000 (0.001), RMSE 1.001 (0.001)), and the huge intervals are gone (1 fit in 1,600, against 83). It misses b by a cell score of -3.8 against the -2 allowed, within
  one standard error. It does not make a normal model suit such data. To adopt it needs a new rule and other data: choosing it now would be choosing by the result.
- **A warning by the share of the most frequent response fails R3.** At 50% it catches 195 of 231 collapsed fits of the simulations with 79 false alarms among 529, and on the real data 17 of 38 (the rest are auction_verification, without ties, and r_wine_red), with 4 false alarms among 802.
- **The better suited models**, CRPS against the default: solar_flare count 0.780 (0.009), ordinal 0.782 (0.009), hurdle 0.786 (0.010); r_wine_red ordinal 0.888 (0.004); the 11 simulations with a hurdle model 0.430 (0.134). The count model does not suit bounded
  ratings (r_wine_red 1.82). The ordinal model was better even where nothing had collapsed (0.842 (0.033), 8 problems).

## Not verified
Why s(x) becomes huge in single draws; other k, numbers of mean trees or data over 2,000 rows; `constant_variance_share`; one chain; the prototype of the floor beyond this study (no test of its own, no model file, no cross-validation).

Files: `study.R`, `analyze.R` (the rules), `after.R`, `exact.R`, `frozen.R`, `explosion.R`, `floor_prototype.patch` (a PROTOTYPE, not applied). The data: `calibration/variance_prior_sd/fetch.R` and `datasets/download_data.R`.
