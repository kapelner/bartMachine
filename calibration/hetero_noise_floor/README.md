# A floor of 0.01 sigma_0 on the noise s(x) of heteroskedastic models: should the engine have it?

**Yes, as an option that is off by default; not always on.** That is the verdict of the rule in the header of `analyze.R`, committed (2dc19563) before any result and not changed. It holds on data that the study which suggested the floor
(`../hetero_noise_collapse`) did not use. Without the floor 377 of 1,920 fits on data with many equal responses explode, with it 35; on the 39 other problems nothing changes. It fails both conditions for being always on. The maintainer decides.

17,400 fits, none failed or non-finite: 87 problems, 20 replicates, 10 settings, GitHub run 53021060996 (commit 47e04173). Exploded: 95% intervals on average over 5 times as wide as those of the constant variance, or over twice its CRPS.
Tables: `results.txt`; looked at after the rule had been applied: `results_after.txt`.

## The floor
`../hetero_noise_collapse/floor_prototype.patch` is not a cut-off. The model is y = f(x) + e1 + e2 with e1 ~ N(0, s^2(x)) and e2 ~ N(0, (0.01 sigma_0)^2), sigma_0 the prior estimate of sigma: the total variance never falls below the floor.
**The sampler is valid for this model.** The trees of f see the total variance s^2(x) + floor^2; then e1 is drawn given f, s and y, and the variance forest is updated given e1 with its usual conjugate leaves. The Metropolis-Hastings steps of both forests are
right as they are, each for its own conditional. `exact_floor.R` compares the draws with a posterior computed by numerical integration: 11 cases agree in mean and sd within 0.015 (`results_exact.txt`).
A **hard floor**, max(s(x), floor) after each draw, would be something else. The variance leaves are drawn, and their moves accepted, as if the likelihood had the variance s^2(x); with the floor in the likelihood that is no longer its conditional. Such a chain targets neither
the model with the floor nor that without it, and the product of the trees keeps falling behind the cut. It would need a Metropolis-Hastings step of its own for the leaves.
The unit of the response does not matter (factors of 1e-6 to 1e6, shifts: differences below 1e-12, `results_scale.txt`), and with the floor off a seeded fit was identical to the unpatched engine's.

## Why s(x) becomes huge in some draws
Traced by taking the 50 variance trees apart (`compensation.R`, `results_compensation.txt`; 60% zeros in one region, n = 1000). log s^2(x) is a sum of 50 leaf values.
- Where the responses are equal, s(x) sinks, to 1e-11 sigma_0 and less at the default length. Almost no tree separates that region cleanly: 47 to 49 of the 50 leaves of the row with the largest s also hold a zero. So the trees must hold large values of both signs, which cancel outside: +23 and -24 at the default length, +40 and -41 after a burn-in of 2,500 (in log
  s^2). With the floor they are +6 and -8.
- They cancel for most rows, not for all. At the row with the largest s they are +34 and -22, or +60 and -42. A leaf's value is an average over some 250 rows, and a row whose s is far too large hardly counts in it: it costs its likelihood only log s. So the chain leaves it, for hundreds of iterations, in 77 to 100% of the draws at some
  training row.
- **The floor is a remedy of the cause.** Below it the likelihood no longer rewards a smaller s, so the large values that have to cancel do not arise. It hides nothing of this. But it repairs only the noise: the mean is still worse than with a constant variance on such data (RMSE 1.15 (0.05) instead of 1.19 (0.06) on the
  simulations, 1.12 on the real data with or without it), and a normal model still does not suit them.

## Results
Floor against no floor, same data and seed. Ratios are geometric means over problems, standard errors over problems in parentheses.

| | CRPS | RMSE | coverage, distance to 95, points | exploded: without, with | burn-in 2,500: CRPS | exploded |
|---|---|---|---|---|---|---|
| many equal responses, 20 simulated | 0.547 (0.148) | 0.961 (0.012) | -0.35 | 116, 0 of 400 | 0.132 (0.109) | 162, 0 |
| many equal responses, 28 real | 0.923 (0.036) | 0.998 (0.003) | -0.20 | 40, 17 of 560 | 0.854 (0.063) | 59, 18 |
| the others, 20 simulated | 0.997 (0.002) | 0.998 (0.002) | -0.06 | 0, 0 of 400 | 1.001 (0.002) | 0, 0 |
| the others, 19 real | 1.002 (0.003) | 1.002 (0.003) | -0.04 | 0, 0 of 380 | 1.002 (0.003) | 0, 0 |

- **It happens on real data**: 201_pol, satellite_image, fertil2, RecreationDemand, bwght and rarely apnea2 and fringe, 7 of 28. A share of equal responses alone does not do it: 17 of the 28 neither exploded nor had a collapsed row at the default length.
- No fit with the floor has huge intervals (at most 4.0 times the constant model's width; without, up to 1e15 times). The 35 left are 201_pol (30) and apnea2 (5), with a CRPS of 2 to 4.3 times: the mean is bad there, floor or not.
- The gain is mostly the exploded fits. Where neither fit exploded the CRPS ratio is 0.949 (0.011).
- With the floor the CRPS against the constant variance is 0.92 (0.04) on the simulated and 0.99 (0.05) on the real data with ties, instead of 1.68 (0.45) and 1.08 (0.06).

| the rule | |
|---|---|
| O1, 1% of the fits explode without | holds: 19.6% |
| O2, 80% fewer with | holds: 91% fewer |
| O3, ties: mean + 2 se of the CRPS and RMSE ratios at most 1.005, coverage | holds |
| O4, the others: the same, no single problem 2% worse | holds: CRPS 0.9993 (0.0016), RMSE 1.0002 (0.0020); chance alone, another seed: 0.9995 (0.0012), 1.0000 (0.0014) |
| O5, real data | holds, both ways |
| A1, truly tiny noise: CRPS there at most 5% higher | **fails**: 1.205 (0.091) where the noise is a tenth of the floor, f is flat and n = 1000; the other seven 0.89 to 1.02 |
| A2, sigma_0 wrong by a factor of 10 | **fails** if 10 times too large: CRPS 1.030 (0.014), up to 1.65; holds if 10 times too small |

- **A sigma_0 far too large is the danger.** The floor is then 0.1 of the right one. That had to be forced by `sig_sq_est`: where the regression misses the mean by far (`n_sine`, sigma_0 is 65 times the noise) or outliers rule it (`n_outliers`) the floor did no harm.
- With truly tiny noise in a part of the space the floor costs up to a fifth of the CRPS in that part and nothing on the whole (1.000 (0.006)).

## Looked at apart: analcatdata_supreme (OpenML 44055, 70% equal responses)
The study of variance_prior_sd = 1 reported while this one ran that the heteroskedastic model breaks down there. The set is in no table above and in no criterion (`supreme.R`, run 53031742141, 240 fits, 20 splits, none failed; `results_supreme.txt`). It explodes in 20 of 20 splits at the default, with a CRPS of 4e4 times the constant model's in the median split and s(x) up to 2e13 sd(y); with
the floor in none, CRPS 0.61, RMSE 0.89 (0.04) instead of 3.18 (0.11). The cause is the one above: leaf values of +64 and -48 at the worst row, +73 and -76 on average at the other rows without the tie; the median s of the tied rows is 1e-15 sd(y), as small as the rounding of f. With the floor +9 and -7, +6 and -11.
Here the mean suffers from the explosion and the floor repairs it too.

## Always on, or an option?
- Always on changes every seeded result of a heteroskedastic model (another draw per row and iteration), so by the repository's rule it needs a documented correction. The case for calling it one is weak: the sampler is right without it, and A1 and A2 failed.
- As an option it must be off by default and leave results identical when off, as the prototype does. It helps only those who know of it: the help of `heteroskedastic` should name the sign (many equal responses, intervals far wider than those of the constant variance).
- The better answer to such data stays a count, hurdle, ordinal or censored model (`../hetero_noise_collapse`).

## What the full implementation would take
- An argument, for example `noise_floor = 0` (a share of sigma_0), only with `heteroskedastic = TRUE`, in `bartMachine`, passed on by `bartMachineCV` and `k_fold_cv`; `bart_options` and the C interface; a field of the model file and its specification; the 13 languages and `bindings/parity.csv`; the MCP server and the skill.
- The variance of a prediction must be s^2(x) + floor^2 in one place, the engine's `augmented_posterior`, so that intervals, log densities, CRPS, posterior predictive draws, the diagnostics and the GPU follow. The prototype leaves that to the caller.
- **The prototype is wrong for censored responses**: `before_trees` draws them with the variance s^2(x) without the floor. Right would be the sum. Models of log(y), linear covariates and random intercepts take the total variance already, but were not tried.
- Tests: the exact cases of `exact_floor.R` in `cpp_tests/`, bit identity with the option off, the model file, one censored case.

## Not verified
Other floors than 0.01 (chosen by the earlier study; not compared again), other numbers of trees and `variance_prior_sd` with the floor, over 2,000 rows, one chain, the floor with censoring, log(y), linear covariates or random intercepts. `results_after.txt` and supreme were not planned.

Files: `fetch.R` (the data), `study.R`, `analyze.R` (the rule), `after.R`, `exact_floor.R`, `compensation.R`, `scale.R`, `supreme.R`, `supreme_tables.R`.
