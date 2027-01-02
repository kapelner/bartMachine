---
title: "Can bartMachine tell when its burn-in is over?"
author: "Adam Kapelner"
output: rmarkdown::html_document
---

**In short: no.** We tried to build it in December 2026: four rules of our own that end the burn-in automatically, and cutoffs of R-hat (Vehtari et al. 2021). None worked well enough to release. This page says what we tried and why it failed, so that nobody has to try it again unawares, and what to do instead. In all studies, the conditions for a success were fixed before we saw the results.

This page is for all 14 languages of bartMachine: they share one engine, so what holds for one holds for all. It writes names as `num_burn_in`; some languages write the same name as `numBurnIn` or `NumBurnIn`.

## The question

bartMachine throws away the first 250 iterations of every chain, the burn-in (`num_burn_in = 250`), and keeps the draws after it. These iterations move the trees from their start, single leaves, towards the posterior distribution. 250 is a fixed number. Your data may need more. It would be convenient if the package looked at the chains and stopped the burn-in by itself once they have arrived.

## What we tried

The usual tests, such as that of Heidelberger and Welch (1983), assume that a chain has converged until the opposite is shown, so short and noisy chains pass them easily. The first three of our rules turn this around: they stop only on evidence that the chains have arrived.

Every rule looked at the chains after 250, 500, 1,000, ... and at most 16,000 iterations. We judged it by chains of 100,000 to 200,000 iterations, which stand for the posterior.

| Rule: the burn-in is over when ... | What happened |
|:--|:--|
| ... *f*(*x*) at each of 50 rows, and σ², have stopped drifting (an equivalence test) | On Friedman's (1991) function it never stopped, with 4, 8 or 16 chains. |
| ... the mean prediction has stopped drifting | On Friedman's function it stopped in 0, 0 and 38% of the runs with 4, 8 and 16 chains. The drift says little about what is left: it was only about 17% of the remaining bias. |
| ... chains from two different starts agree (related to the nested R-hat of Margossian et al. 2024) | It stopped in 0, 0 and 20% of the runs on Friedman's function. And agreement proves nothing: every start that the package offers is off in nearly the same direction. |
| ... a curve fitted to σ² and the number of leaves has levelled off | It stopped, but too early in 13, 21 and 29% of the cases with 4, 8 and 16 chains, where we allowed 5%. |
| ... R-hat is below 1.01, 1.05 or 1.1 | Never reached on Friedman's function. The cutoffs of 1.05 and 1.1 were reached nearly always on the two easy data sets, where 250 iterations were enough anyway. |

Two of these rules might have served as a warning at least ("your burn-in was too short"). They did not: with 8 chains, the rule of the two starts warned about every model, and the fitted curve about 87% of those that a longer burn-in helped, but also about 51% of those that it did not help.

## Why it fails

- **BART's chains move slowly.** Each chain wanders so slowly between different sets of trees that its averages stay noisy. On Friedman's function, showing that a drift is below a tenth of a posterior standard deviation would take about 270 chains.
- **They slow down as they go.** The distance that is left falls by about the same share with every *doubling* of the iterations. At every moment the recent past looks as if the chains had nearly arrived.
- **All chains start on the same side.** Chains that agree with each other can all be wrong together. No rule that only looks at the draws can see that.

## It would not tell you what to do either

Suppose that we had a perfect rule. A longer burn-in does bring the chains closer to the posterior, on all data sets that we tried. But closer to the posterior is not always better at predicting:

![Left: the distance from the posterior falls with the burn-in for all three data sets. Right: the error of the predictions rises by 16% on Friedman's function and falls by 10% on the step function and by 21% on the energy efficiency data.](burn_in_distance_and_error.png)

*Fits with 8 chains and 1,000 draws. The means of 4 simulated data sets for Friedman's and the step function (n = 1,000), and of 2 random splits of the energy efficiency data. The error is that of f(x) for the simulated data and that of y for the real data.*

On Friedman's smooth function, 16,000 iterations predict 16% worse than 250. On the energy efficiency data, which have little noise, they predict 21% better. The left side cannot tell you which of these cases is yours. Held-out data can.

## What to do instead

**For better predictions, compare a few values of `num_burn_in` by cross-validation.** Use the same folds for all. Here are 1,000 records of ten predictors and two responses: a smooth function of the predictors, and one with jumps and little noise. The data are simulated. R's code draws them; the other languages read the same data from [burn_in.csv](https://github.com/kapelner/bartMachine/blob/HEAD/bindings/vignette/data/burn_in.csv). Choose your language:

<!-- examples -->

Each block is taken from the vignette of its language, which runs it. What a block uses but does not define, such as a function that reads a CSV file, is defined there. The result is the same in every language, the error (RMSE) of the predictions out of fold:

<!-- output -->

This took about 9 seconds on 4 cores. We ran it with three more seeds, too. Two results came back every time: 4,000 iterations were the worst choice for the smooth function, and 1,000 beat 250 for the function with jumps. The small difference between 250 and 1,000 for the smooth function changed its sign. So trust a difference only if it comes back with another seed.

A longer burn-in is most worth trying when there is little noise, or many predictors of which few matter.

**For regression, use 4 chains or more** (`num_chains = 4`). On 35 real data sets this lowered the error by 5% on average against a single chain, and 95% prediction intervals covered 95.4% of the new responses instead of 92.8%. For classification it gained nothing.

**Do not expect a default that does it for you.** We also tested a better start as a default, `num_warm_start`, whose first iterations draw every tree from the root down (He and Hahn 2023). With 5 to 60 such iterations the error on real data was 0.97 to 1.00 times today's, never clearly below 1, at 1.2 to 3 times the time.

**Read the diagnostics for what they are.** The summary of a model, `bart_machine_convergence_diagnostics` and, while a model is being built, `bart_machine_progress` show R-hat, effective sample sizes and the sampling error of the mean prediction. A large R-hat is common for BART and does not mean that the predictions are bad. A small sampling error does not mean that the burn-in is over.

## What we did not try

- **Coupled chains** (Biswas, Jacob and Vanetti 2019) give a real upper bound on the distance from the posterior. For 50 trees that change their shape, we do not know whether two chains would ever meet.
- **A start from the other side**, from trees that are too large. The engine cannot do that today.

If you have an idea, or data on which one of these rules works, please [open an issue](https://github.com/kapelner/bartMachine/issues).

## Limits of these studies

Most of the evidence is simulated: two to four data sets for each function, of 200 to 1,000 records. The real data sets have at most about 3,000 records. The models have 50 trees, the default. The posterior itself is only known through long chains, which still disagreed on the hardest data, so small distances cannot be judged there.

The reports, with all numbers, standard errors, scripts and what went wrong, are in the repository of bartMachine:
[the first rule and R-hat](https://github.com/kapelner/bartMachine/blob/v2.4.0/calibration/auto_burn_in/REPORT.md),
[the drift of the mean prediction](https://github.com/kapelner/bartMachine/blob/v2.4.0/calibration/auto_stop/REPORT.md),
[the two starts and the fitted curve](https://github.com/kapelner/bartMachine/blob/v2.4.0/calibration/two_starts/REPORT.md),
[the number of chains](https://github.com/kapelner/bartMachine/blob/v2.4.0/calibration/num_chains/REPORT.md) and
[the warm start](https://github.com/kapelner/bartMachine/blob/v2.4.0/calibration/warm_start_default/REPORT.md).

## References

- Biswas, N., Jacob, P. E. & Vanetti, P. (2019). Estimating convergence of Markov chains with L-lag couplings. *Advances in Neural Information Processing Systems* 32.
- Friedman, J. H. (1991). Multivariate adaptive regression splines. *The Annals of Statistics* 19(1), 1--67.
- He, J. & Hahn, P. R. (2023). Stochastic tree ensembles for regularized nonlinear regression. *Journal of the American Statistical Association* 118(541), 551--570.
- Heidelberger, P. & Welch, P. D. (1983). Simulation run length control in the presence of an initial transient. *Operations Research* 31(6), 1109--1144.
- Margossian, C. C., Hoffman, M. D., Sountsov, P., Riou-Durand, L., Vehtari, A. & Gelman, A. (2024). Nested R-hat: assessing the convergence of Markov chain Monte Carlo when running many short chains. *Bayesian Analysis*. arXiv:2110.13017.
- Vehtari, A., Gelman, A., Simpson, D., Carpenter, B. & Bürkner, P.-C. (2021). Rank-normalization, folding, and localization: an improved R-hat for assessing convergence of MCMC. *Bayesian Analysis* 16(2), 667--718.
