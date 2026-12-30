# Choosing a regression by the log predictive density, and comparing heteroskedastic models

`bartMachineCV(loss_function = "log_density")` and `heteroskedastic_cvs = c(FALSE, TRUE)` (2.4.0) against the default, the out-of-fold RMSE with constant variance.
`study.R` fits (29 problems, 10 replicates or splits each, 24 settings: 6,960 points; the harness is that of `../cv_grid_study`), `analyze.R` replays the choices. The rules are in
its header and were committed (9af7f168) before any fit. All numbers are in `results.txt`. Log densities are times 100: 1 is about 1% more held-out density. Standard errors, over problems, in
parentheses.

| choice | log density, less that of today | held-out RMSE, ratio | coverage of f | coverage of y | heteroskedastic |
|---|---|---|---|---|---|
| today: RMSE, constant variance | 0 | 1 | 97.8 | 94.5 | 0% |
| log density, constant variance | 5.3 (5.5) | 0.994 (0.006) | 97.8 | 94.3 | 0% |
| log density, both kinds compared | 37.6 (20.4) | 1.018 (0.015) | 97.5 | 94.7 | 61% |
| log density, always heteroskedastic | 37.3 (20.5) | 1.024 (0.015) | 97.4 | 94.9 | 100% |
| log density, heteroskedastic if a test rejects | 27.8 (11.7) | 1.003 (0.013) | 97.6 | 94.8 | 58% |

- **The defaults stay.** The log density alone fails its rule (1a: the gain is within one standard error; 1b: +4.0% RMSE on forestfires). Comparing both kinds fails too (2a: 1.8 standard errors, over all
  problems 37.6 (20.4), over the real data 90.8 (57.0); 2b: +1.8% RMSE on average, +31% on cpu, and coverage of f 2.2 points lower on one simulation).
- **The comparison chooses well.** It takes the heteroskedastic model in 100% of the replicates where the noise varies clearly, in 25% where its standard deviation varies only 1.5 to 1 (there that model
  predicts slightly worse anyway), and in 1% where the noise is constant. The Breusch-Pagan and White tests: 100%, 45%, 10%. By the RMSE: 68%, 0%, 8%. Under heavy tails (t with 3 degrees of freedom, constant scale) it
  takes the wrong kind in 70%, which nevertheless predicts better. By rule 3 it is the advice for prediction intervals: always fitting the heteroskedastic model comes within 0.3 of it, but costs 1 to 3 where the noise is constant.
- **What it buys**: with varying noise the 95% prediction intervals cover 96.9, 95.8 and 93.3% in the terciles of the true noise, against 99.2, 97.7 and 85.0% today.
- **What it costs**: on real data the log density rose on all 10 sets, but the RMSE of the chosen model was 31% (cpu), 29% (boston) and 23% (parkinsonstotal) higher; the other seven were within 6%. The
  variance forest probably takes up residuals that the mean could have explained (not tested). Where only the mean matters, keep the RMSE.
  Later: the loss on cpu was not confirmed on 20 new splits at the same settings (k = 2, 200 trees; RMSE of heteroskedastic over constant variance 0.966 (0.130), against 1.194 (0.032) on boston and 1.246 (0.022) on parkinsonstotal).
- **Narrow intervals for f cannot be seen by it**, as expected: over all settings the coverage of f falls from 98.1% (k = 2) to 94.2% (k = 5), and the log density picks k = 5 about as often (37%) as the RMSE (42%). Here
  most intervals for f still cover more than 95%; the lowest mean of a problem at k = 5 among its picks is 87.4%.
- **Shared models stay on** for this loss (rule 4): choosing by reweighted models costs 0.54 (0.34) against models of their own, less than another seed does (1.43 (1.27)), in half the time. This passes by the
  standard error, not by the bound of 0.2.

The log density is unbounded below, so a few badly missed responses can dominate it: on cpu and forestfires, whose responses have long tails, the replicates differ by hundreds, which is why the standard errors over the
real data are large.

In the run on GitHub (52597986122) a mistake in `study.R` made every one of the 17 jobs fit all problems instead of its own share. The copies compared were identical but for the times; `results.txt` is from
one of them. The mistake is corrected.
