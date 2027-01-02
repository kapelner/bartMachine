<!-- Made by bindings/vignette/make_calibration.py from R/vignettes/bartMachine.Rnw: do not edit. -->
A Bayesian model should be accurate and its intervals should cover at their stated rate. The `calibration` folder of the package's `git` repository holds a study that checks both and compares bartMachine with other packages. This section introduces those packages and the design of the study, and reports its results for version 2.3.0, together with those of smaller studies of the sampler, the tests and the other models.

## The packages compared

The study fits five other general-purpose R packages that implement the model of Chipman, George, and McCulloch (2010):

- BayesTree (Chipman and McCulloch 2016) is the original implementation, by the authors of the method. It does not keep the trees, so the test data must be given when the model is built.

- BART (Sparapani, Spanbauer, and McCulloch 2021) covers continuous, binary, categorical and time-to-event outcomes.

- dbarts (Dorie, Chipman, and McCulloch 2026) has a fast C++ sampler that can be updated from R and so embedded in larger Bayesian models.

- stochtree (Herren et al. 2026) supports supervised learning and causal inference, and can start its chains with the fast "grow-from-root" algorithm of XBART (He, Yalov, and Hahn 2019).

- flexBART (Deshpande et al. 2026) splits on sets of levels of a categorical predictor instead of on dummy variables (Deshpande 2025).

Packages that fit a different model, such as soft trees, are not part of the study. Linear regression and the random forests of randomForest (Liaw and Wiener 2002) and ranger (Wright and Ziegler 2017) serve as references from outside BART. The models of *Models built on the fits* and the additions to the sampler are compared with the functions of BART, dbarts and stochtree for the same models and, for causal effects, with bartCause, which builds on dbarts, and the causal forests of grf.

Of the other languages for which bartMachine has a package (*Other languages*), we found maintained and released BART packages with an engine of their own only in Python. Two of them are compared with bartmachine, the Python package of bartMachine:

- bartz (Petrillo 2024) fits the same model with JAX, which compiles it for the processor or for a GPU. The depth of its trees is limited, by default to 5.

- pymc-bart (Quiroga et al. 2022) makes BART a component of models written in PyMC, with any likelihood. It samples the trees by particle Gibbs.

## Design

Every BART package used 200 trees and four chains of 250 burn-in iterations and 250 kept draws. bartMachine was fit twice: at its other defaults, which is what a user gets (and which for binary classification keep 1,500 draws instead of 1,000), and with the model that the other packages fit (`sparse = FALSE, sample_k = FALSE`). Only the second fit is compared with them, and their priors were set to those of bartMachine wherever an argument allows it, so that the comparison is of implementations. (Small differences remain, such as the candidate split values and the smallest leaf that BART allows.) The data were:

- **Simulations** with a known $f$: the Friedman function (also with correlated predictors, many noise predictors, noise whose variance changes with a predictor, and heavy-tailed noise), and linear, step and sparse functions, for $n = 250$ and $n = 1{,}000$. There are versions for regression and for balanced and imbalanced classification. bartMachine at its defaults was fit to 100 replicates of each setting, and the other BART packages and the matched bartMachine to the first 10 of them. The other models have simulations of their own (*The other models*).

- **Real data**, by 10-fold cross-validation: 28 data sets of the repository, the 35 regression tasks of OpenML-CTR23 (Fischer et al. 2023) and 57 binary classification tasks of PMLB (Olson et al. 2017). The other BART packages were run on the 28 repository data sets only, on 16 of them for three or five of the ten folds.

## Results

Unless another source is named, the numbers of this section are from the runs of December 23, 2026 with a development version of 2.3.0 (commit `a5c75b0`) on GitHub's Linux machines with four cores. Two earlier runs (commits `ee7013c` and `ab89ff4`) gave the same regression, multiclass and other models' results. Those of `bart_machine_causal` are of December 24 (commit `98d11ae`), with its new default. Every fit of the study keeps 1,000 draws, except that bartMachine at its defaults keeps 1,500 for two classes, as a user gets. With 1,000, as in the earlier runs, these models were as accurate, but had fewer effective draws.

In the tables, "repository" is the 28 data sets of the package's repository, a number in parentheses is a standard error, and the coverage is that of 95% intervals, in percent. The "former defaults" are those of version 2.2.0 (`sparse = FALSE, sample_k = FALSE`).

### Regression

**Interval coverage.** Prediction intervals cover at their stated rate, in the simulations and on real data, and credible intervals are conservative (Table 1; but see the warning about one chain in *Credible intervals and prediction intervals*). The coverage is an average over $\boldsymbol{x}$. When the variance of the noise is not constant, a single $\sigma^2$ cannot be right everywhere: the intervals are too wide where the noise is low and too narrow where it is high, although the average looks fine. `heteroskedastic = TRUE` repairs this (Table 10).

|  | Sets | Prediction Median | Prediction Range | Credible Median | Credible Range | Convergence R̂ | Convergence ESS | Convergence R̂ ≤ 1.1 |
|---|---|---|---|---|---|---|---|---|
| **Regression, simulations** |  |  |  |  |  |  |  |  |
| assumptions hold, n = 250 | 6 | 94.8 | 94.5–97.9 | 98.7 | 97.2–99.8 | 1.04 | 92 | 14 |
| assumptions hold, n = 1,000 | 6 | 95.1 | 94.5–95.7 | 98.9 | 98.5–99.6 | 1.16 | 20 | 0 |
| heavy-tailed noise | 2 | 95.3 | 95.3–95.3 | 98.4 | 98.3–98.6 | 1.12 | 45 | 0 |
| unequal variance, n = 1,000 | 1 | 93.1 |  | 98.5 |  | 1.16 | 20 | 0 |
| – least noisy third | 1 | 99.9 |  |  |  |  |  |  |
| – middle noisy third | 1 | 95.1 |  |  |  |  |  |  |
| – most noisy third | 1 | 84.4 |  |  |  |  |  |  |
| **Regression, real data** |  |  |  |  |  |  |  |  |
| repository | 21 | 94.5 | 91.4–99.0 |  |  | 1.06 | 59 | 21 |
| OpenML-CTR23 | 35 | 94.7 | 89.3–99.3 |  |  | 1.23 | 14 | 6 |
| **Two classes, simulations** |  |  |  |  |  |  |  |  |
| balanced | 16 |  |  | 98.5 | 96.8–99.9 | 1.02 | 281 | 68 |
| about 7% positives | 16 |  |  | 98.3 | 97.5–99.5 | 1.03 | 199 | 69 |
| **Two classes, real data** |  |  |  |  |  |  |  |  |
| repository | 7 |  |  |  |  | 1.19 | 19 | 14 |
| PMLB | 57 |  |  |  |  | 1.03 | 122 | 42 |

**Table 1.** Coverage of the 95% prediction intervals of $y$ and credible intervals of $f(\boldsymbol{x})$ or $P(Y = 1 \mid \boldsymbol{x})$, in percent, and convergence, of bartMachine at its defaults with 200 trees. "Sets" are settings of the simulations, with 100 data sets each, or real data sets, with 10 folds each; the median and the range are over them. The thirds are those of the test data by the size of the noise. $\hat{R}$ and ESS (effective draws, of 1,000 for regression and 1,500 for two classes) are medians for $f(\boldsymbol{x})$; the last column is the percentage of fits whose largest $\hat{R}$, over $f(\boldsymbol{x})$, $\sigma^2$ and the number of leaves, is at most 1.1. The standard error of the coverage in one setting is at most 0.4 points, and in one real data set at most 2.3.

**Accuracy against other BART packages.** With the same model and matched priors the packages are close (Table 2). In the simulations flexBART was slightly but consistently more accurate than bartMachine, and on the median real data set bartMachine was slightly more accurate than each of the others. (The 21 sets come from 15 sources; over these, only the difference from BART is clearly more than noise.) The small `cpu` data set, whose predictors are heavy-tailed, stands apart: there only BART did worse than bartMachine. Split values from a grid (`num_cuts`, *Split values from a grid*) are worth trying on such data. Follow-up experiments (Table 3) point to the prior of the split values, a part of the model that the settings do not match. flexBART also allows splits that leave one side without records, which makes its trees effectively smaller; without such splits its advantage in the simulations with 10 predictors disappeared. On six of the real data sets, all five packages were about as accurate as bartMachine once their split values were spread evenly over the ranks of the data, as bartMachine's are, instead of over the range of the predictor. Neither prior is better in general: on six other real sources bartMachine had no clear advantage over flexBART or dbarts. The simulated predictors are uniform, so there the two are nearly the same. When we made them skewed, bartMachine's error was 9% below dbarts's if $f$ varied evenly over the ranks of the predictors, and 9% above it if $f$ varied evenly over their range.

|  | bartMachine | BayesTree | BART | dbarts | stochtree | flexBART |
|---|---|---|---|---|---|---|
| **RMSE of bartMachine divided by the package's (below 1: bartMachine is better)** |  |  |  |  |  |  |
| 16 simulations |  | 1.00 | 1.01 | 1.00 | 1.01 | 1.03 |
| – bartMachine better |  | 8 of 16 | 6 of 16 | 8 of 16 | 4 of 16 | 3 of 16 |
| 21 real data sets |  | 0.98 | 0.98 | 0.99 | 0.98 | 0.99 |
| – bartMachine better |  | 15 of 21 | 19 of 21 | 14 of 21 | 15 of 21 | 15 of 21 |
| – cpu data, n = 209 |  | 2.45 | 0.64 | 1.32 | 1.66 | 1.39 |
| **Each package** |  |  |  |  |  |  |
| Coverage of f, credible | 98.4% | 98.0% | 97.6% | 98.0% | 98.0% | 98.2% |
| Coverage of y, prediction | 94.7% | 95.0% | 94.8% | 94.9% | 95.0% | 95.2% |
| R̂ of σ², simulations | 1.22 | 1.18 | 1.19 | 1.20 | 1.22 | 1.20 |
| R̂ of f(x), simulations | 1.20 | 1.19 | 1.23 | 1.20 | 1.26 | 1.23 |
| Seconds per fit, n = 1,000 | 0.5 | 54.5 | 14.1 | 1.0 | 14.6 | 4.8 |
| – bartMachine: % faster |  | 99% | 97% | 53% | 97% | 90% |
| CPU seconds per fit, n = 1,000 | 1.6 | 54.5 | 14.1 | 3.7 | 55.7 | 4.8 |
| – bartMachine: % faster |  | 97% | 89% | 57% | 97% | 67% |
| Effective draws per CPU second | 8.3 | 0.2 | 0.9 | 3.9 | 0.2 | 2.7 |
| Peak memory in MB, n = 1,000 | 44 | 79 | 59 | 127 | 308 | 82 |
| – bartMachine: % less RAM used |  | 45% | 25% | 65% | 86% | 46% |

**Table 2.** Regression: bartMachine and five other BART packages with the same model and matched settings (for bartMachine: `sparse = FALSE, sample_k = FALSE`). The error ratios are medians over the settings or data sets, and for `cpu` the mean over five folds. RMSE is against the true $f$ in the simulations (10 data sets per setting) and out-of-sample on the real data (3 to 10 folds). Coverage, times, effective draws of $f(\boldsymbol{x})$ and memory are medians over the well-specified regression simulations (the last four with $n = 1{,}000$), and $\hat{R}$ is the median over the fits of all regression simulations; the intervals are at 95%. The chains of BayesTree and BART were run one after another, so compare their CPU seconds, which add up all threads. "% faster" and "% less RAM used" are how much less time or memory bartMachine took, in percent of the package's.

| RMSE of bartMachine divided by that of | 14 simulations | 6 real data sets |
|---|---|---|
| flexBART | 1.038 (0.004) | 0.986 (0.006) |
| – without padding of the range | 1.007 (0.005) | 0.988 (0.004) |
| – splits between the node's data values only | 1.001 (0.003) | 1.003 (0.004) |
| – predictors replaced by ranks |  | 0.998 (0.001) |
| dbarts |  | 0.981 (0.008) |
| – predictors replaced by ranks |  | 1.000 (0.002) |

**Table 3.** Follow-up experiments on the split values: geometric means of RMSE ratios over the regression simulations with 10 predictors (10 new data sets each) and over six real data sets without `cpu` (two repeats of five-fold cross-validation), with standard errors over settings or data sets.

**The defaults and other methods.** At its own defaults bartMachine is more accurate than Table 2 shows, because the sparse prior (*Informed prior information on covariates*) ignores useless predictors: it beat the former defaults in every simulation, by most with 300 predictors (Table 4). (BART offers a sparse prior too; it was not run.) It beat random forests in every simulation and on most of the OpenML-CTR23 tasks, but was only level with randomForest on the repository data. It lost to randomForest by most on `forest_fires`, whose response is skewed and about half zeros, and on `treemodel_high_p`, with as many predictors as records. Where $f$ is linear, least squares is far better and should be used. The built-in handling of missing values is about as good as mean imputation or better, and best where large responses made values more likely to be missing (*Incorporating missing data*).

|  | Data | Sets | Median | Smallest | Largest | Below 1 |
|---|---|---|---|---|---|---|
| **bartMachine at its defaults, divided by** |  |  |  |  |  |  |
| randomForest | simulations | 16 | 0.40 | 0.21 | 0.88 | 16 of 16 |
|  | OpenML-CTR23 | 35 | 0.91 | 0.16 | 1.34 | 25 of 35 |
|  | repository | 21 | 1.00 | 0.57 | 1.30 | 10 of 21 |
| ranger | simulations | 16 | 0.40 | 0.13 | 0.88 | 16 of 16 |
|  | OpenML-CTR23 | 35 | 0.88 | 0.10 | 1.41 | 25 of 35 |
|  | repository | 21 | 0.97 | 0.25 | 1.09 | 14 of 21 |
| least squares | simulations, nonlinear f | 13 | 0.26 | 0.09 | 0.42 | 13 of 13 |
|  | simulations, linear f | 2 | 2.77 | 2.19 | 3.35 | 0 of 2 |
|  | OpenML-CTR23 | 35 | 0.71 | 0.06 | 1.54 | 31 of 35 |
|  | repository | 19 | 0.76 | 0.22 | 0.95 | 19 of 19 |
| former defaults | simulations, 10 predictors | 14 | 0.90 | 0.80 | 0.93 | 14 of 14 |
|  | simulations, 300 predictors | 2 | 0.47 | 0.38 | 0.55 | 2 of 2 |
| former defaults, tuned | simulations | 16 | 0.98 | 0.38 | 1.25 | 10 of 16 |
| **Former defaults tuned by bartMachineCV, divided by the same untuned** |  |  |  |  |  |  |
|  | simulations | 16 | 0.93 | 0.68 | 1.02 | 13 of 16 |
|  | repository | 21 | 1.00 | 0.96 | 1.19 | 7 of 21 |
| **Built-in handling of missing values, divided by mean imputation** |  |  |  |  |  |  |
|  | repository | 9 | 0.98 | 0.91 | 1.02 | 6 of 9 |

**Table 4.** Regression: ratios of RMSEs (below 1: the first is better). The ratio of a simulated setting or a real data set is the mean over its data sets or folds; the table shows the median, the smallest and the largest of these ratios, and in how many settings or data sets it was below 1. Simulations: 100 data sets per setting against random forests and least squares, 10 against the former defaults.

### Classification

**Two classes.** The intervals of the probabilities are conservative in balanced and in imbalanced problems (Table 1). With the same model and matched settings the BART packages are as close as in regression (Table 5), although on the `ionosphere` data bartMachine had the highest Brier score of the six packages; it is the largest ratio of the repository data for each of them. At its defaults bartMachine beat the probability forest of ranger in every simulation and on most real data sets. On two PMLB tasks it was no better than predicting the share of each class. The new defaults had a lower Brier score than the former ones on `ionosphere` and the four letter recognition tasks of the repository, and a higher one on `breastcancer` and `pima_tr2`, by differences within the noise. In the simulations they made little difference; the largest gains came with few useful predictors and balanced classes.

|  | Data | Sets | Median | Smallest | Largest | Below 1 |
|---|---|---|---|---|---|---|
| **bartMachine with the model of the other packages, divided by** |  |  |  |  |  |  |
| BayesTree | simulations | 32 | 1.00 | 1.00 | 1.00 | 15 of 32 |
|  | repository | 7 | 1.00 | 0.98 | 1.11 | 4 of 7 |
| BART | simulations | 32 | 1.00 | 1.00 | 1.01 | 14 of 32 |
|  | repository | 7 | 1.00 | 0.96 | 1.08 | 5 of 7 |
| dbarts | simulations | 32 | 1.00 | 1.00 | 1.00 | 20 of 32 |
|  | repository | 7 | 0.99 | 0.98 | 1.11 | 6 of 7 |
| stochtree | simulations | 32 | 1.00 | 0.98 | 1.00 | 16 of 32 |
|  | repository | 7 | 0.97 | 0.95 | 1.09 | 4 of 7 |
| flexBART | simulations | 32 | 1.00 | 0.99 | 1.01 | 19 of 32 |
|  | repository | 7 | 0.99 | 0.97 | 1.09 | 4 of 7 |
| **bartMachine at its defaults, divided by** |  |  |  |  |  |  |
| ranger | simulations, balanced | 16 | 0.94 | 0.75 | 0.98 | 16 of 16 |
|  | simulations, imbalanced | 16 | 0.95 | 0.89 | 0.98 | 16 of 16 |
|  | PMLB | 57 | 0.93 | 0.00 | 1.31 | 50 of 57 |
|  | repository | 7 | 0.91 | 0.76 | 1.09 | 6 of 7 |
| share of each class | PMLB | 57 | 0.43 | 0.00 | 1.03 | 55 of 57 |
|  | repository | 7 | 0.22 | 0.11 | 0.71 | 7 of 7 |
| former defaults | simulations, balanced | 16 | 0.99 | 0.92 | 1.00 | 16 of 16 |
|  | simulations, imbalanced | 16 | 0.99 | 0.98 | 1.00 | 14 of 16 |
|  | repository | 7 | 0.81 | 0.62 | 1.05 | 5 of 7 |
| former defaults, tuned | simulations | 32 | 0.99 | 0.94 | 1.00 | 31 of 32 |
|  | repository | 7 | 0.98 | 0.85 | 1.06 | 4 of 7 |
| **Former defaults tuned by bartMachineCV, divided by the same untuned** |  |  |  |  |  |  |
|  | simulations | 32 | 1.00 | 0.97 | 1.03 | 4 of 32 |
|  | repository | 7 | 0.79 | 0.63 | 1.00 | 6 of 7 |

**Table 5.** Classification with two classes: ratios of Brier scores (below 1: the first is better), with the settings of Table 2. The ratio of a simulated setting or a real data set is that of the mean scores over its data sets or folds; the table shows the median, the smallest and the largest of these ratios, and in how many settings or data sets it was below 1. Simulations: 100 data sets per setting against ranger, 10 otherwise.

**More than two classes.** No method of *More than two classes* is best everywhere, and random forests are often better on real data (Table 6). In the simulations every method beat ranger, by little, and the intervals of the class probabilities were conservative. On the real data the default, `"probit_independent"`, beat ranger only on `waveform` and `digit_rec`, and lost by most on `glass`, `wine_red` and the 26 letters. It is also the slowest method; `"sequential"` is the fastest. With `"sequential"` and the model of `BART::mbart`, the two packages had practically the same Brier scores.

|  | Classes | Brier score seq. | Brier score indep. | Brier score probit | Brier score ranger | Seconds per fit seq. | Seconds per fit indep. | Seconds per fit probit | Seconds per fit ranger |
|---|---|---|---|---|---|---|---|---|---|
| **Simulations, 100 data sets** |  |  |  |  |  |  |  |  |  |
| independent utilities | 3 | 0.557 | 0.559 | 0.557 | 0.564 | 0.6 | 1.6 | 0.7 | 0.1 |
| correlated utilities | 3 | 0.437 | 0.442 | 0.440 | 0.453 | 0.5 | 1.4 | 0.6 | 0.1 |
| ordered classes | 4 | 0.634 | 0.635 | 0.635 | 0.638 | 1.0 | 2.3 | 1.2 | 0.1 |
| two rare classes | 6 | 0.746 | 0.747 | 0.743 | 0.748 | 1.4 | 3.7 | 2.1 | 0.1 |
| many classes | 26 | 0.939 | 0.937 |  | 0.947 | 6.2 | 17.0 |  | 0.2 |
| **Real data, 10-fold cross-validation** |  |  |  |  |  |  |  |  |  |
| iris | 3 | 0.065 | 0.071 | 0.069 | 0.060 | 0.6 | 0.9 | 0.6 | 0.0 |
| waveform | 3 | 0.211 | 0.205 | 0.210 | 0.237 | 1.5 | 3.3 | 1.9 | 0.3 |
| vehicle | 4 | 0.308 | 0.310 | 0.278 | 0.294 | 1.0 | 1.9 | 1.2 | 0.1 |
| glass | 6 | 0.436 | 0.423 | 0.388 | 0.347 | 0.7 | 1.2 | 0.9 | 0.0 |
| wine_red | 6 | 0.504 | 0.507 | 0.506 | 0.434 | 3.2 | 6.2 | 4.4 | 0.2 |
| digit_rec | 10 | 0.088 | 0.085 |  | 0.121 | 4.8 | 9.9 |  | 0.2 |
| letterrecognition | 26 | 0.477 | 0.424 |  | 0.330 | 8.2 | 20.4 |  | 0.2 |

**Table 6.** Multiclass Brier score (the sum over the classes of the squared errors of the probabilities, averaged over the records) and seconds per fit with four chains, of `"sequential"` (seq.), `"probit_independent"` (indep., the default) and `"probit"` at bartMachine's defaults with 200 trees, and of ranger. `"probit"` was not run with ten or more classes. The simulations have $n = 500$, the real data at most 2,000 records. The standard error of a Brier score is at most 0.002 in the simulations and 0.025 on the real data. The 95% credible intervals of the class probabilities covered 95.8% to 99.4% in the simulations.

### Packages in Python

This comparison was made entirely in Python: bartmachine (the engine of this package, called from Python), bartz 0.15.0 and pymc-bart 0.14.0 were fit to the same data, each fit in a process of its own, on GitHub's Linux machines with four cores and no GPU (December 28, 2026, commit `4415b62`; 16 of the 18 real data sets again the next day, after a correction of the study's code for pymc-bart that changed no result of the other packages). The functions, sizes and settings of the simulations are those of the main study, with 10 data sets per setting drawn in Python; the real data are 12 regression and 6 classification sets of the repository, on 3 to 10 folds. bartz was given the priors of bartMachine. Those of pymc-bart cannot all be matched: it sets the standard deviation of its leaf values itself, during the burn-in, and it centers $f$ at the mean of $y$. It was fit twice, with the trees, chains and iterations of the other packages, and with its own defaults (50 trees, of which a tenth is updated in an iteration, and 1,000 iterations of burn-in and 1,000 kept in each of four chains).

|  | bartmachine | bartz | pymc-bart same budget | pymc-bart its defaults |
|---|---|---|---|---|
| **Error of bartmachine divided by the package's (below 1: bartmachine is better)** |  |  |  |  |
| RMSE, 16 simulations |  | 0.99 | 0.95 | 0.81 |
| – bartmachine better |  | 9 of 16 | 10 of 16 | 13 of 16 |
| RMSE, 12 real data sets |  | 0.99 | 0.94 | 0.87 |
| – bartmachine better |  | 7 of 12 | 10 of 12 | 10 of 12 |
| Brier score, 32 simulations |  | 1.00 | 1.00 | 1.00 |
| – bartmachine better |  | 18 of 32 | 24 of 32 | 11 of 32 |
| Brier score, 6 real data sets |  | 1.00 | 1.15 | 1.10 |
| – bartmachine better |  | 2 of 6 | 1 of 6 | 1 of 6 |
| **Each package** |  |  |  |  |
| Coverage of f, credible | 98.6% | 98.4% | 95.5% | 91.7% |
| Coverage of y, prediction | 95.6% | 95.4% | 94.6% | 96.9% |
| Coverage of P(Y = 1 \| x), credible | 98.4% | 98.4% | 90.0% | 95.6% |
| R̂ of f(x), regression | 1.23 | 1.22 | 1.13 | 1.43 |
| Seconds per fit, n = 1,000 | 0.3 | 8.2 | 71.4 | 9.9 |
| – compiled before | 0.3 | 2.7 | 73.6 | 9.0 |
| CPU seconds per fit, n = 1,000 | 1.1 | 19.0 | 194.3 | 26.3 |
| Effective draws per CPU second | 10.5 | 0.6 | 0.1 | 0.2 |
| Peak memory in MB, n = 1,000 | 37 | 675 | 6,758 | 912 |
| **Seconds per fit by the number of rows, Friedman function (compiled before)** |  |  |  |  |
| n = 1,000 | 0.3 (0.3) | 10.0 (2.7) | 74 (78) | 11 (10) |
| n = 10,000 | 2.0 (2.0) | 15.4 (9.2) | 415 (436) | 45 (45) |
| n = 100,000 | 25.6 (24.5) | 70.4 (61.9) | not run | not run |

**Table 7.** BART packages in Python: bartmachine with the model of the other packages (`sparse=False, sample_k=False`), bartz and pymc-bart, the latter with the same numbers of trees, chains and iterations (all trees updated in each) and with its defaults. The error ratios are medians over the settings or data sets. Coverage is the median over the fits of the simulations, for regression the well-specified ones, and $\hat{R}$ that of all regression simulations; times, memory and effective draws of $f(\boldsymbol{x})$ are medians over the well-specified regression simulations with $n = 1{,}000$. Seconds are for one fit in a new process, including what the package compiles for the data but not its import; "compiled before" is the same fit repeated in that process. The last rows are medians of three data sets.

**bartz** has the same model, and it agrees with bartmachine: errors, coverage and convergence are about the same (Table 7). The largest differences on real data went both ways. On `cpu` the error of bartmachine was 21% higher, as against other packages with a grid of split values (Table 2), and on `pole` 13% lower. bartmachine was faster at every size, but its lead shrinks as the data grow: a fit with 1,000 rows took bartz 34 times as long, or 9 times once it was compiled, and one with 100,000 rows 2.7 times as long. bartz is made for large data on a GPU, which was not tested here.

**pymc-bart** was more accurate where $f$ is linear, with an error 32% below that of bartmachine for $n = 1{,}000$ (25% below that of its defaults). The reason is the size of the leaf values: pymc-bart reduces their standard deviation during the burn-in, here to 0.4 of ours. In a follow-up on the same data, bartmachine was as accurate with that standard deviation, which is $k$ of about 5, and `sample_k=True` closed about 80% of the gap. Such a large $k$ is no better default: for $n = 250$ it raised the error by about 20% on the Friedman and step functions. `bartMachineCV` has $k = 5$ in its grid for regression. pymc-bart was also more accurate in telling one letter from the others in `letterrecognition`: there the Brier score of bartmachine was 10 to 26% higher. The size of the leaf values does not explain this, and we do not know the reason. bartmachine at its defaults was better than pymc-bart on all four letters. In regression bartmachine was mostly more accurate, most clearly on the real data. With 300 predictors the credible intervals of $f$ of pymc-bart covered only 80 to 83% of its values, and 59 to 69% at its defaults. It was also by far the slowest and used the most memory. Its strength lies elsewhere, in likelihoods and models that the other packages do not offer. One correction was needed to compare it. Version 0.14.0 starts the tree sampler of every chain from the same seed and does not use PyMC's `random_seed` for it. As installed, the four chains of a classification were copies of one another, so that $\hat{R}$ could not show a lack of convergence. We gave each chain a seed of its own (`calibration/python_bakeoff/check_seeds.py` shows both).

The defaults of bartmachine were again better than the model compared here, in all 16 settings of the regression simulations.

### The other models

Table 8 compares the models of *Extensions of the model* and *Models built on the fits* with the truth of simulations and with a package that fits the same kind of model. Their credible intervals mostly cover too much rather than too little. With the same model, bartMachine was about as accurate as the other packages: clearly better for heavily censored responses and with the variance forest, and at most slightly worse elsewhere. At its defaults it was clearly more accurate than BART for survival, competing risks and recurrent events, also on the same 10 data sets. The comparisons with other packages rest on 10 data sets each.

| Model | Estimated | Defaults RMSE | Defaults Cov. | Same model RMSE | Same model Cov. | Other package | Other package RMSE | Other package Cov. |
|---|---|---|---|---|---|---|---|---|
| Causal, nonlinear | unit effects | 0.346 | 97.8 | 0.329 | 97.6 | bartCause | 0.342 | 96.1 |
| Causal, targeted | unit effects | 0.352 | 98.5 | 0.395 | 96.9 | bartCause | 0.395 | 94.8 |
| Causal, binary y | unit effects | 0.091 | 96.2 | 0.101 | 96.2 | bartCause | 0.099 | 92.9 |
| Causal forest | unit effects | 0.616 | 95.2 | 0.676 | 93.1 | stochtree | 0.715 | 87.2 |
| Survival | survival curve | 0.085 | 97.5 | 0.097 | 99.0 | BART | 0.096 | 98.5 |
| Competing risks | incidence, cause 1 | 0.080 | 99.6 | 0.104 | 99.0 | BART | 0.102 | 99.2 |
| Recurrent events | intensity | 0.025 | 99.6 | 0.039 | 99.1 | BART | 0.037 | 98.9 |
| Hurdle | mean of y | 0.895 | 99.6 |  |  |  |  |  |
| Censored, 61% | f(x) | 0.269 | 99.3 | 0.279 | 99.2 | BART | 1.404 | 56.0 |
| Censored, 14% | f(x) | 0.194 | 99.4 | 0.184 | 99.6 | BART | 0.174 | 99.7 |
| Random intercepts | f(x) + b_g | 0.565 | 98.3 | 0.653 | 98.2 | dbarts | 0.645 | 97.9 |
| Linear part | f(x) | 0.204 | 99.4 |  |  |  |  |  |
| Heteroskedastic | f(x) | 0.436 | 98.5 | 0.506 | 98.3 | stochtree | 0.563 | 94.8 |
| Ordinal, probit | probabilities | 0.068 | 98.4 |  |  |  |  |  |

**Table 8.** RMSE and coverage in percent of the 95% credible intervals, against the truth of simulations with $n = 500$ (survival and competing risks 300; recurrent events 150 subjects). "Defaults": bartMachine with 200 trees and otherwise its defaults, 100 data sets. "Same model": with the model of the other package, on the first 10 data sets, as the other package. (For the Bayesian causal forest that is the default model on these 10 data sets.) The functions are `bartc` of bartCause; `surv.bart`, `crisk.bart`, `pbart` and `abart` of BART; `rbart_vi` of dbarts; and `bcf` and `bart` of stochtree.

**Causal effects.** The intervals of the average effect cover at about their stated rate over 100 data sets, although the estimates have a small bias in two of the three simulations (Table 9). Under targeted selection, where treatment is more likely for units with a higher expected response, the causal forest of grf, which is not a BART model, was strongly biased and its interval nearly always missed. Coverage from 10 data sets says little more than that. The Bayesian causal forest (*Bayesian causal forests*) estimated the unit effects better than one forest with the treatment as a predictor, by most when the effect was the same for all units.

| Simulation | Method | Sets | Average effect Bias | Average effect Cov. | Average effect Width | Unit effects RMSE | Unit effects Cov. |
|---|---|---|---|---|---|---|---|
| **bart_machine_causal and other packages, n = 500** |  |  |  |  |  |  |  |
| nonlinear | bartMachine | 100 | -0.047 (0.010) | 98 | 0.47 | 0.346 (0.006) | 97.8 |
|  | – same model | 10 | -0.043 (0.035) | 90 | 0.47 | 0.329 (0.020) | 97.6 |
|  | bartCause | 10 | -0.032 (0.036) | 90 | 0.44 | 0.342 (0.017) | 96.1 |
|  | grf | 10 | -0.011 (0.041) | 90 | 0.45 | 0.420 (0.015) | 70.8 |
| targeted selection | bartMachine | 100 | 0.006 (0.014) | 95 | 0.57 | 0.352 (0.008) | 98.5 |
|  | – same model | 10 | 0.065 (0.045) | 90 | 0.55 | 0.395 (0.031) | 96.9 |
|  | bartCause | 10 | -0.023 (0.044) | 100 | 0.55 | 0.395 (0.028) | 94.8 |
|  | grf | 10 | 0.418 (0.049) | 10 | 0.51 | 0.555 (0.034) | 60.9 |
| binary y | bartMachine | 100 | -0.017 (0.004) | 96 | 0.17 | 0.091 (0.002) | 96.2 |
|  | – same model | 10 | -0.054 (0.011) | 80 | 0.18 | 0.101 (0.004) | 96.2 |
|  | bartCause | 10 | -0.048 (0.010) | 100 | 0.17 | 0.099 (0.004) | 92.9 |
|  | grf | 10 | -0.040 (0.009) | 90 | 0.16 | 0.106 (0.004) | 76.2 |
| **Bayesian causal forest and one forest with the treatment as a predictor** |  |  |  |  |  |  |  |
| same effect, n = 500 | causal forest | 100 | 0.003 (0.015) | 93 | 0.56 | 0.279 (0.009) | 99.2 |
|  | one forest | 100 | 0.022 (0.014) | 99 | 0.57 | 0.412 (0.009) | 99.3 |
| same effect, n = 2,000 | causal forest | 100 | 0.005 (0.006) | 97 | 0.26 | 0.110 (0.004) | 99.5 |
|  | one forest | 100 | 0.010 (0.006) | 98 | 0.27 | 0.199 (0.005) | 99.2 |
| varying effect, n = 500 | causal forest | 100 | 0.031 (0.015) | 96 | 0.60 | 0.616 (0.011) | 95.2 |
|  | one forest | 100 | 0.056 (0.015) | 94 | 0.60 | 0.652 (0.010) | 96.8 |
| varying effect, n = 2,000 | causal forest | 100 | 0.002 (0.006) | 98 | 0.26 | 0.308 (0.004) | 96.1 |
|  | one forest | 100 | 0.009 (0.006) | 97 | 0.27 | 0.347 (0.004) | 97.4 |

**Table 9.** Effects of a binary treatment: bias, coverage and mean width of the 95% interval of the average effect, and RMSE and coverage for the effects of the units, over the number of data sets in the column "Sets". The simulations of the two parts differ; those of the second have targeted selection. "Same model": bartMachine with the model of bartCause.

**Heteroskedastic BART.** The variance forest repairs the coverage where the noise is largest and improves the estimate of $f$ (Table 10). There is a price where the noise is constant: with many predictors and few records the RMSE of $f$ was clearly higher than with one $\sigma^2$. On the real `forestfires` data the intervals were much narrower but covered too little: a variance forest does not make a skewed response normal.

**Censored responses.** Ignoring the censoring gives a large error and intervals of $f$ that miss it half of the time when most responses are censored. `abart` has a large error in that case too (Table 8). It was biased upward under heavy censoring in every use of it that we tried, while the two packages agree under light censoring.

**Hurdle model.** It beat a plain model of $y$ in the simulation and on `forest_fires`. But there a plain model of $\log(1 + y)$ did as well, with a lower absolute error and narrower intervals.

**Random intercepts.** They improve a little on giving the group to the trees as a factor. The intercepts are well estimated, but their variance is not: it is overestimated, and its interval misses the truth much too often, also with more records. Do not read $\tau^2$ as an estimate of the between-group variance when there are few groups.

| Data | Model | RMSE | Coverage f | Coverage y | Coverage y, noisiest | Width y |
|---|---|---|---|---|---|---|
| **Unequal variance** |  |  |  |  |  |  |
| simulation, n = 500 | one σ² | 0.569 (0.005) | 98.2 | 92.6 | 80.6 | 4.5 |
|  | variance forest | 0.436 (0.004) | 98.5 | 95.5 | 94.5 | 4.3 |
| simulation, n = 2,000 | one σ² | 0.418 (0.004) | 98.0 | 92.9 | 80.5 | 4.3 |
|  | variance forest | 0.232 (0.001) | 98.4 | 96.0 | 95.4 | 3.9 |
| forestfires | one σ² | 65.7 (12.0) |  | 95.0 |  | 139.6 |
|  | variance forest | 47.3 (14.6) |  | 91.3 |  | 76.3 |
| **Equal variance, 300 predictors** |  |  |  |  |  |  |
| simulation, n = 500 | one σ² | 0.815 (0.010) | 99.1 | 96.5 | 96.5 | 5.7 |
|  | variance forest | 0.993 (0.011) | 98.5 | 96.9 | 96.9 | 6.4 |
| simulation, n = 2,000 | one σ² | 0.393 (0.002) | 98.9 | 95.6 | 95.6 | 4.3 |
|  | variance forest | 0.399 (0.002) | 98.8 | 96.0 | 96.0 | 4.5 |
| **Censored responses, n = 500** |  |  |  |  |  |  |
| 61% censored | ignored | 0.929 (0.006) | 51.7 | 97.9 |  | 4.3 |
|  | modelled | 0.269 (0.004) | 99.3 | 94.9 |  | 2.2 |
| 14% censored | ignored | 0.267 (0.004) | 97.9 | 98.3 |  | 2.7 |
|  | modelled | 0.194 (0.003) | 99.4 | 94.9 |  | 2.1 |
| **Many zeros** |  |  |  |  |  |  |
| simulation, n = 500 | plain model | 1.466 (0.029) | 98.3 | 94.6 |  | 17.4 |
|  | hurdle model | 0.895 (0.014) | 99.6 | 97.3 |  | 13.4 |
| forest_fires | plain model | 60.3 (13.2) |  | 93.8 |  | 128.3 |
|  | plain model of log(1 + y) | 45.8 (15.1) |  | 94.6 |  | 51.1 |
|  | hurdle model | 46.5 (14.6) |  | 96.5 |  | 96.3 |
| **20 groups** |  |  |  |  |  |  |
| n = 500 | group as a factor | 0.598 (0.004) | 98.0 | 94.5 |  | 4.5 |
|  | random intercepts | 0.565 (0.004) | 98.3 | 94.4 |  | 4.4 |
| n = 2,000 | group as a factor | 0.349 (0.002) | 98.5 | 95.2 |  | 4.2 |
|  | random intercepts | 0.345 (0.002) | 98.5 | 95.0 |  | 4.2 |
| **Variance of the 20 intercepts, true value 1: posterior mean in place of the RMSE, and coverage** |  |  |  |  |  |  |
| τ², n = 500 | random intercepts | 1.59 (0.04) | 82.0 |  |  |  |
| τ², n = 2,000 | random intercepts | 1.60 (0.04) | 77.0 |  |  |  |

**Table 10.** The additions of *Extensions of the model* and the hurdle model against bartMachine without them, all at the defaults with 200 trees. RMSE is that of $f$ or the mean of $y$ in the simulations and of $y$ on the real data. Coverage is that of the 95% credible intervals of $f$ and prediction intervals of $y$, also in the third of the data with the most noise, and the width is that of the prediction intervals (for censored responses on the logarithmic scale). 100 data sets each; 10 folds on the real data. The mean absolute errors on `forest_fires` are 24.9, 13.0 and 19.1, in the order of the rows, and the correlation of the estimated with the true intercepts is 0.973 for $n = 500$ and 0.994 for $n = 2{,}000$.

**Ordinal responses.** The link matters for the intervals (Table 11). With the link that generated the data they are conservative. With the other link they cover too little, worst in the outer levels, and more data make it worse. The log loss hardly tells the two links apart.

| Link of the data | Link used | RMSE | Coverage All levels | Coverage Worst outer | Log loss | Seconds |
|---|---|---|---|---|---|---|
| probit, n = 500 | probit | 0.068 (0.001) | 98.4 | 98.3 | 1.172 (0.002) | 0.4 |
|  | cloglog | 0.077 (0.001) | 90.0 | 75.0 | 1.184 (0.002) | 0.6 |
| probit, n = 2,000 | probit | 0.043 (0.000) | 99.2 | 99.1 | 1.147 (0.002) | 1.0 |
|  | cloglog | 0.055 (0.000) | 85.6 | 68.6 | 1.164 (0.002) | 1.8 |
| cloglog, n = 500 | cloglog | 0.067 (0.001) | 97.9 | 98.1 | 1.167 (0.002) | 0.6 |
|  | probit | 0.075 (0.001) | 91.2 | 79.7 | 1.180 (0.002) | 0.4 |
| cloglog, n = 2,000 | cloglog | 0.041 (0.000) | 99.2 | 99.1 | 1.144 (0.002) | 1.7 |
|  | probit | 0.054 (0.000) | 86.1 | 73.6 | 1.159 (0.002) | 1.0 |

**Table 11.** Ordinal responses with four levels: RMSE of the class probabilities, coverage of their 95% credible intervals over all levels and in the worse covered of the two outer levels, log loss and seconds per fit, over 100 data sets.

### Does the sampler draw from the right posterior?

It does wherever we could check it. Good coverage alone would not show this, so Table 12 compares the draws with known answers, and the engines and versions with each other:

- **Exact posteriors.** With six records all possible trees can be enumerated and the posterior computed exactly, by code that shares nothing with the engine. The configurations checked cover missing data, interaction constraints, the sparse prior, a sampled $k$, grids of cuts, every tree proposal, the linear part, random intercepts, censoring, the leaf updates of the second forests and both ordinal links. One of three runs with three trees exceeded our limit and a longer one did not, which we take for chance. The checks do find errors: a first version of `change_any_node` failed. Not checked in this way are the models with two forests as a whole.

- **Simulation-based calibration.** Data are simulated from the prior, and the rank of the true value among the posterior draws must be uniform. It is when the prior is fixed in advance. In practice bartMachine sets its priors from the data, and its default is now the sparse prior, so the prior it uses is not the one the data of the approximate check were simulated from; the posterior is then slightly overconfident. Longer chains, more chains and other starting trees did not remove a similar excess in an earlier study with the Java engine; fixing the prior did.

- **Versions.** The C++ engine reproduced the Java engine's trees when given its random numbers, and with its own the results of the calibration study changed no more than by chance. The exact simulation-based calibration, run with the Java engine, therefore speaks for the model with the former defaults in the present one too. The main change since is that of the defaults in version 2.3.0 (Table 4).

| Check | Compared | Size | Result | Engine |
|---|---|---|---|---|
| Exact posterior, one tree | frequencies of the trees | 36 configurations, 16 or more chains of 200,000 draws or more | all agree | 2.3.0 |
| Exact posterior, two trees | trees and σ² | twice 16 chains of 200,000 draws | agree; mean of σ² 0.06076 exactly, 0.06085 and 0.06072 in the chains | 2.2.0 |
| Exact posterior, three trees | trees and σ² | three runs, the last of 32 chains of 400,000 draws | two of three within the limit; mean of σ² in the last 0.05853, 0.05851 exactly | 2.2.0 |
| Exact posterior, multinomial probit | trees, class probabilities, covariances | chains of 100,000 draws | largest \|z\| 2.78 (independent utilities) and 2.24 (correlated) | 2.3.0 |
| Simulation-based calibration, fixed prior | f(x) | 1,500 data sets | coverage 94.8%; 19.9% of the ranks in the outer fifth (20% expected; standard error 0.2) | 1.4.5 |
|  | σ² | 1,500 data sets | coverage 94.5% (standard error 0.6) | 1.4.5 |
| The same, approximate | f(x) | 100 data sets | 23.1% of the ranks in the outer fifth (standard error 0.8) | 2.3.0 |
| Same random numbers | trees and all numbers | 32 models | same trees; largest relative difference 7 × 10⁻¹⁵ | 1.4.5, 2.0.0 |
| Same data | error, coverage, width, convergence | 3,309 comparisons | 3.8% with p < 0.05, 0.7% with p < 0.01 | 1.4.5, 2.0.0 |

**Table 12.** Checks of the sampler, and of the engines against each other. "Engine" is the version checked, or the two compared; 1.4.5 has the Java engine and 2.0.0 the first C++ engine. The "outer fifth" is the lowest and the highest tenth of the ranks.

### Tests and tools for interpretation

**Covariate tests.** `cov_importance_test` keeps its level, and is much weaker for classification than for regression (Table 13): it always found the predictors tested in regression, but with a binary response made from the same function it often missed the weak one and sometimes the strong one. With three classes, unordered or ordered, it found the strong one every time.

**Linearity test.** `linearity_test` keeps its level, also when the noise has unequal variances. The test of earlier versions, which permuted the residuals, did not: one row of the table shows it on the same data, and is the reason for the present null distribution (*Is a linear model enough?*). A nonlinear part half as large as the noise is always found with $n = 500$, but with $n = 100$ often missed unless it is quadratic, and one a quarter as large is often missed with $n = 500$ too.

|  | Sets | Regression n = 250 | Regression n = 500 | Two classes n = 250 | Two classes n = 500 |
|---|---|---|---|---|---|
| **cov_importance_test, no effect: should be at most about 5%** |  |  |  |  |  |
| all predictors, response without signal | 200 | 3.5 | 3.0 | 6.0 | 3.0 |
| one useless predictor (x₆) | 200 | 3.5 | 4.5 | 4.0 | 4.0 |
| **cov_importance_test, an effect: should be high** |  |  |  |  |  |
| all predictors | 50 | 100.0 | 100.0 | 98.0 | 100.0 |
| a weak predictor (x₅) | 50 | 100.0 | 100.0 | 30.0 | 66.0 |
| a strong predictor (x₁) | 50 | 100.0 | 100.0 | 78.0 | 92.0 |
| **cov_importance_test, n = 250: multiclass, ordinal** |  |  |  |  |  |
| all predictors, response without signal | 100 | 3.0 | 3.0 |  |  |
| one useless predictor (x₆) | 100 | 3.0 | 4.0 |  |  |
| all predictors | 25 | 100.0 | 100.0 |  |  |
| a weak predictor (x₅) | 25 | 68.0 | 76.0 |  |  |
| a strong predictor (x₁) | 25 | 100.0 | 100.0 |  |  |
| **linearity_test (first column: n = 100), linear f: at most about 5%** |  |  |  |  |  |
| equal variance | 200 | 3.5 | 6.5 |  |  |
| equal variance, correlated predictors | 200 | 5.0 | 2.0 |  |  |
| unequal variance | 200 | 4.0 | 6.0 |  |  |
| unequal variance, former test | 200 | 1.0 | 10.5 |  |  |
| **linearity_test (first column: n = 100), nonlinear part 1/4 of the noise** |  |  |  |  |  |
| quadratic | 100 | 25.0 | 65.0 |  |  |
| quadratic, correlated predictors | 100 | 26.0 | 71.0 |  |  |
| interaction | 100 | 9.0 | 62.0 |  |  |
| step | 100 | 15.0 | 54.0 |  |  |
| Friedman's function | 100 | 16.0 | 62.0 |  |  |
| **linearity_test (first column: n = 100), nonlinear part 1/2 of the noise** |  |  |  |  |  |
| quadratic | 100 | 78.0 | 100.0 |  |  |
| quadratic, correlated predictors | 100 | 81.0 | 100.0 |  |  |
| interaction | 100 | 40.0 | 100.0 |  |  |
| step | 100 | 55.0 | 100.0 |  |  |
| Friedman's function | 100 | 44.0 | 100.0 |  |  |

**Table 13.** Percentage of data sets in which the tests rejected at the 5% level. `cov_importance_test`: Friedman's function with ten predictors, at the defaults. `linearity_test`: five predictors, at the defaults; the size of the nonlinear part is the standard deviation of what a linear model cannot capture, relative to that of the noise. With a nonlinear part as large as the noise the test rejected in at least 96% of the data sets in each of the five simulations, also with $n = 100$. The former test is that of the runs of December 21 (commit `e29ded5`). The standard error is at most 1.8 points with 200 data sets (2.2 for the former test), 5.0 with 100, 6.7 with 50 and 9.3 with 25.

**Variable selection.** All three rules keep their promises (Table 14). The Local rule's is for each predictor, so with ten useless ones it often selects at least one. *Variable selection by permutation* discusses why the Global Max rule finds less.

**Checks of the assumptions.** The error rates and power of the tests of constant variance and of independence are in *Constant variance* and *Independence of the rows*.

**Other tools.** The bands and intervals of the tools cover the truth, and the rankings found the useful predictors and interactions in every data set. The error of `k_fold_cv` is pessimistic; one reason is that each fold's model sees only four fifths of the records.

|  | Sets | n = 250 | n = 500 |
|---|---|---|---|
| **var_selection_by_permute, no useful predictor: should be at most about 5%** |  |  |  |
| Local: share of the useless predictors selected | 100 | 3.7 | 4.5 |
| Global Max: data sets with any selection | 100 | 4.0 | 3.0 |
| Global SE: data sets with any selection | 100 | 4.0 | 2.0 |
| Local: data sets with any selection (not bounded by 5%) | 100 | 34.0 | 40.0 |
| **The same, share of the five useful of 20 predictors found: should be high** |  |  |  |
| Local: Friedman's function, regression | 50 | 100.0 | 100.0 |
| Global Max: Friedman's function, regression | 50 | 95.2 | 88.8 |
| Local: Friedman's function, two classes | 50 | 78.0 | 90.0 |
| Global Max: Friedman's function, two classes | 50 | 43.2 | 65.2 |
| Local: small linear effects | 50 | 59.2 | 68.4 |
| Global Max: small linear effects | 50 | 30.8 | 36.0 |
| **Coverage of 95% intervals** |  |  |  |
| pd_plot, three predictors | 50 |  | 97.6–98.9 |
| bart_machine_hazard_ratio, at each time | 50 |  | 95.2 |
| bart_machine_aft_survival, survival curves | 50 |  | 98.9–99.1 |
| **Data sets in which the useful ones are ranked first** |  |  |  |
| interaction_investigator, two interactions | 50 |  | 100 |
| investigate_var_importance, five of 20 | 50 |  | 100 |
| **Error above that on new data** |  |  |  |
| k_fold_cv (second column: n = 1,000) | 50 | 11.9 | 9.0 |

**Table 14.** Variable selection and the tools for interpretation, in percent, at bartMachine's defaults (200 trees for the intervals). The standard error of the share of useful predictors found is at most 3.1 points.

### Tuning, convergence and speed

**Tuning.** The new defaults bring much of what tuning used to (Tables 4 and 5). The study tunes the former default model with `bartMachineCV`. That helped in the regression simulations and on the real classification data, but not on the real regression data or in the classification simulations. The new defaults, untuned, were better than the tuned former model in most simulations, and about level with it on the real classification data. The tuned model remained better where $f$ is linear. What tuning adds to the new defaults was not studied.

**Convergence.** No package mixes well at these chain lengths: $\hat{R}$ is far above 1.01 (*Multiple chains*) for each of them (Table 2). With bartMachine's defaults the effective draws of $f(\boldsymbol{x})$ are few, fewer with more records. Every $\hat{R}$ is below 1.1 in about two thirds of the fits of the classification simulations and 42% of those of the PMLB tasks, but in few fits of the other data (Table 1). The coverage in that table was reached with chains like these.

**Speed.** bartMachine was the fastest package, used the least memory and gave the most effective draws per CPU second, ahead of dbarts (Table 2).

### The same results everywhere

The same seed gives the same model, bit for bit, on every platform that we test. GitHub runs these checks regularly (the results are those of December 22, 2026):

- R's tests compare seeded fits with stored results by `identical`, with one and two threads. They passed on Linux, macOS and Windows, on Linux also with the development and previous versions of R and with an R built without long doubles.

- The packages of twelve other languages and the C interface reproduced the 60 predictions of a reference model in the last bit, on Linux, macOS and Windows (Swift and Erlang: not on Windows). Stata needs a license, so its plugin is tested there with a stand-in for Stata.

- The engine's own tests passed with two compilers, on an ARM processor, and under tools that detect memory errors, undefined behavior and data races.

These checks found real errors during the development of 2.3.0. On Windows the package crashed at the first model with several threads, and results differed in the last digits because a function of the system's mathematical library rounds incorrectly. Both are corrected.

### Comparison of versions

The change of engine did not change the results (last rows of Table 12). The change of the defaults in version 2.3.0 did, mostly for the better (Tables 4 and 5).

### Limitations

- The comparisons with other packages in the simulations rest on 10 replicates per setting, so differences of a few percent should not be over-interpreted. The other packages were not run on OpenML-CTR23 and PMLB.

- The packages in Python were compared without a GPU, on fewer real data sets than those in R, and on three data sets per size in the study of time.

- The 21 real regression data sets of Table 2 come from only 15 sources (the Boston housing data are in it five times). Counted by source, only the difference between bartMachine and BART is clearly more than chance.

- Five of the eight simulated functions of the main study are the Friedman function in some form, and nearly all predictors are uniform. The simulations of Table 8 have one or two designs per model.

- All fits of the main study have 200 trees and four chains; the default of bartMachine is 50 trees.

- The study stops with an error only when prediction intervals cover too little or a test rejects too often by more than chance allows for the number of settings. All runs used here passed, but so did the earlier run with the former linearity test, which rejected too often with unequal variances: passing is weaker evidence than the numbers themselves.

The full tables are in `calibration/REPORT.md`, `calibration/REPORT-extended.md` and `calibration/REPORT-python.md` in the repository. The study is rerun every month.
