# Heteroskedastic models whose chains start at a constant variance

`heteroskedastic = TRUE, constant_variance_share = 0.5` (2.4.0) fits the mean forest at a constant variance during the first half of the burn-in; then the variance forest gives the weights. Why: where a few
rows have responses far from the rest, a chain can explain them by a large s(x) instead of a jump of the mean, and it stays there, because the mean then weighs those rows by 1 / s^2(x).
**The option only changes where chains start. It leaves the posterior alone, so it can only help chains that have not converged**; where the posterior itself prefers the noise (r_boston), it does nothing.

`study.R` makes the fits, `analyze.R` holds the rules, committed (e5fda5ce) before any result of the study. The tables are in `results.txt` and `results_pilot.txt`, the shards in `plan.json`. GitHub runs 52797120317 (pilot, 2,800 fits),
52798970232 (study, 12,960 fits; long chains, 600). None failed, and none has a missing RMSE or log density.

## Design
In the first part the model is the one of constant variance to the bit: the chain draws sigma^2 from its usual prior and has no weights (`cpp_tests/test_augment.cpp` compares the draws with those of the constant model of the same seed).
It is a share of the burn-in, not a number of iterations, so that it follows `num_burn_in` and the short chains of `cv_chain_share`.
The variance forest already follows the residuals meanwhile. The alternative, to let it wait (`variance_waits.patch`), gains nothing: over the pilot's 14 problems its log density x 100 is lower by 0.31 (0.16) for a
quarter and 0.32 (0.12) for a half, the RMSE is the same; it saves 6% and 12% of the time.

## Results
Against today's start, k = 2, means of 50 and 200 trees, 4 chains, 1000 draws. Ratios of the RMSE, differences of the log density x 100; standard errors over problems in parentheses.

| | quarter of 250 | half of 250 | 250 of 500 | 500, none of it |
|---|---|---|---|---|
| held-out RMSE, jump in 4% and 10% of the rows (4 problems) | 0.589 (0.086) | 0.496 (0.084) | 0.460 (0.072) | 0.951 (0.031) |
| log density there | 6.74 (2.84) | 8.09 (2.90) | 9.49 (2.87) | 1.33 (0.65) |
| RMSE of f, all jumps, 1 to 30% (8) | 0.701 (0.095) | 0.610 (0.106) | 0.552 (0.098) | 0.949 (0.022) |
| log density, large noise in 4% of the rows, no jump (2) | 0.02 (0.28) | 0.26 (0.08) | 0.34 (0.15) | 0.10 (0.12) |
| log density, varying noise (8) | -0.11 (0.08) | -0.25 (0.11) | 0.49 (0.30) | 0.67 (0.31) |
| log density, constant noise (4) | -0.06 (0.17) | -0.02 (0.12) | 0.26 (0.35) | 0.25 (0.28) |
| RMSE, 10 real data sets | 1.012 (0.015) | 1.005 (0.015) | 0.993 (0.020) | 0.991 (0.009) |
| log density, r_cpu | -487 (243) | -626 (230) | -550 (230) | -44 (25) |
| time | 0.98 | 0.97 | 1.42 | 1.48 |

- **Jumps.** The gain is large, and a longer burn-in without the option does not give it. It depends on the constant-variance chain having found the jump: with 250 rows (10 in the group) and 200 trees half of 250 iterations
  is often too few, and 250 of 500 does better. Against a constant variance the option comes close at n = 1000 (4%: 0.371 against 0.354), less so at n = 250 (0.731 against 0.473).
- **Where the noise explanation is right** (`noise4`) there is no harm: the start at the constant variance is forgotten.
- **r_cpu (209 rows) is harmed.** With half the log density is worse in all 20 splits at 200 trees and in 16 at 50; the median loss, over splits and numbers of trees, is 0.7 per response. The mean forest takes on the few largest responses, s(x) is then
  small near them, and new large responses fall outside the predictive distribution. The chains there are not converged either way.
- **r_parkinsonstotal**: half lowers the RMSE by 6.7%, but 500 iterations without the option lower it by 8.1%.
- Coverage of f is 0.3 to 0.5 points higher on average, 0.7 lower at most; coverage of y by thirds of the noise moves by at most 0.5 points on average. R-hat hardly changes.
- **The posterior stays** (50 trees, burn-in 5000, thinning 20, 4,000 draws, 10 replicates): on the 6 of 20 problems whose chains converge, half and none are as far apart as two seeds of none (ratio 1.01 for f, 1.09 for log s). On
  the others without a jump the ratios are alike. With a jump the chains keep the explanation they start with even at this length: at 4% and n = 250 the RMSE is 1.6 with the option and 3.5 without.
  There the median R-hat without the option is 1.04: all four chains agree on the noise explanation, so **R-hat does not reveal it**. Which of the two explanations has more posterior mass was not determined.

## Recommendation
**Keep the default 0.** Rule 1 (useful as an option) holds for every length. No length qualifies as the default: quarter and half fail rule 2a, on r_cpu; quarter also 2b, there too; 250 of 500 fails 2a, 2d (R-hat of f + 0.030, of a chain
that explores more) and 2e (time). Without r_cpu, looked at afterwards, the log density over all problems is higher by 1.7 (0.9) with half, and by 0.7 (0.9) over the problems without a jump: no loss there, but no gain to set against r_cpu.
The option is for data where a small group may have a mean of its own: the sign is a constant-variance model that predicts clearly better than the heteroskedastic one. Then use 0.5, and rather 0.5 of a burn-in of 500 with few rows.
Compare the two by the held-out log density.

## Not measured
Other k and `sample_k`; one chain; the default with the warm start (possible now, during the first part only); models of log(y), with a linear part or with censoring (tested, not studied); other variance forests than 50 trees.

Seen on the way: on r_wine_red, whose response has six values, the predictive density of some held-out rows is practically 0 in long chains (and rarely in short ones), with and without the option: s(x) collapses where equal
responses are fitted exactly.
