# Log-linear BART (Murray 2021): multinomial logistic classification, Poisson and negative binomial regression

## NEWS: New features
* `multiclass_method = "logit"`: multinomial logistic classification with log-linear BART (Murray 2021), one forest per class and no reference class. It works with everything
  the other multiclass methods work with (posterior draws, credible intervals, `bartMachineCV()`, `cov_importance_test()`, `pd_plot()`, saving, ...). The default stays `"probit_independent"`.
* `bart_machine_count()`: Poisson and negative binomial regression for counts, with exposures; `predict()` gives the expected counts with credible intervals, exact prediction
  intervals of new counts and the probability of a zero. `bart_machine_save()` and `bart_machine_load()` take these models; so far only R reads their files.

## FINISHED: 2.4.0 Log-linear multinomial and count regression (Murray 2021)
- [x] "Murray's (2021) log-linear multinomial logistic BART ... the same machinery gives Poisson and negative-binomial count regression."
  - The user went ahead without the item's condition (that both multiclass methods of 2.3.0 disappoint); a benchmark is to decide which method leads. The default is unchanged.
  - Engine: `bart_log_linear.{h,cpp}` on the rate leaves of the cloglog link (`Settings::log_rate_leaves`), whose shape statistic is now a sum of counts (`Chain::set_counts`; without
    counts the draws are the same bits). Logit: K forests, one phi_i ~ Exp(sum_k f_k(x_i)) per record and iteration. Poisson: no latent variable. Negative binomial: kappa by slice sampling with
    xi integrated out, then xi_i ~ Gamma(kappa + y_i, kappa + mean_i).
  - Departures from the paper: the leaf prior is the log-gamma alone, not the even mixture of it with its mirror image; kappa by a slice step, not a random walk; zero inflation is not built. The two
    priors have the same mean and variance, and at the default 50 trees the prior of log f(x) differs by 0.006 in total variation (`calibration/log_linear/README.md`).
  - Exact posterior (`calibration/log_linear/exact_check_log_linear.R`, 16 runs x 200,000 draws, seeds 101-116): all 12 checks pass, total variation 0.011-0.029 over 441-5409 trees and 0.002-0.004 for
    products of trees and three classes. A first small run (12 x 20,000) missed the threshold in 2 of the 12 (Poisson with missing data; negative binomial, change any node); with 10 times the draws both
    pass, and with 24 x 400,000 (seeds 1001-1024) the second has mean z^2 1.12 and total variation 0.0067, so it was chance in rare trees. Engines made wrong on purpose by 10% in the prior sd or one
    exposure fail all 5 checks tried, with |z| of 19 to 254 in the posterior means.

  - Benchmark: `"logit"` is in `calibration/study_multiclass.R`, with two new settings whose truth is multinomial logistic (mnl-3, mnl-rare-6). A small local run (README) gives no verdict: a little worse than
    `"probit_independent"` in the 7 simulations (log loss +0.004 to +0.009), better on the 6 real datasets (-0.005 to -0.045). The full run is still to do.
  - Recovery of known rates: `calibration/log_linear/README.md`.
  - `RESULT bit-identity ok v2.3.0 tree`; `test ok` (4531 passed); `test-cpp ok`; `sanitize ok address`; `checks ok`; `skill-recipes ok`; `mcp-test ok`; `test-lang ok` in all 13 languages. `check` ends with 1 WARNING (`-march=native`
    of this machine's R) and 1 NOTE (URLs behind the sandbox's proxy).

## ROADMAP
- [ ] The log-linear models in every language: `bart_machine_count`, `predict.bartMachineCount`, `print.bartMachineCount`, `summary.bartMachineCount` and `bartMachine` with
      `multiclass_method logit`. The engine has them (`fit_count` and `count_at` in `bart_wrappers.h`, `MulticlassMethod::logit`); the C and C++ interfaces, the packages of every language and the MCP
      servers do not, and refuse their model files (kinds 15 and 23) by name.
- Remove the item "Log-linear multinomial and count regression (Murray 2021)" of 2.4.0, its row of the table and its introduction. Its evidence rests on a mistake that FINISHED.md (2.3.0, the table with
  BART::mbart2) and the vignette (section on multiclass classification) repeat: BART::mbart2 is not Murray's model. It fits K separate binary logit models, class k against the rest
  (`gbart(type = "lbart")` per class, BART 2.9.10), and normalizes their odds, so its results on real data say nothing about log-linear BART.
