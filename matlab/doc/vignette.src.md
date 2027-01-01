# The vignette: bartMachine in MATLAB and Octave
<!-- Generated from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit the source, not this file. -->

This is the counterpart in MATLAB of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression
Trees* (Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought
up to date with version 2.3.0). Please cite that article. It has the same sections, data, settings and seeds, with the code, outputs and figures of
the toolbox `bartmachine`, for MATLAB and GNU Octave.

This page is a script in MATLAB's publishing markup, `doc/Vignette.m`, which `doc/make_vignette.py` writes from the Markdown of `doc/vignette.src.md`.
With the folder that holds `+bartmachine` on the path, `publish('Vignette.m')` in MATLAB, run from the folder `doc`, runs every block of code in order
and makes a page with what they printed and their figures; Octave runs it with `run('Vignette.m')`. `doc/check_vignette.py` runs the script in Octave
and compares every number that it checks with the same number printed by R's vignette (`bindings/vignette/r_outputs.txt` in the repository): the
engine is the same, so the numbers are the same. The small functions that the script uses besides the toolbox (to read the CSV files, to summarize a
model as R's `print` does, and the like) are in `doc/private`.

Where the toolbox has no counterpart of an R function, this page says so; where a few lines of MATLAB make one, they are shown. Left out, as they
concern R alone: the changes since the original publication, backwards compatibility with the Java versions of bartMachine, and the interoperability
with other R packages and with AI assistants. The calibration study of R's vignette, which compares bartMachine with other R packages, is in the
repository's `calibration-report.md` (see *Calibration and other packages*).

Copyright (c) 2014 Adam Kapelner, MIT license.

# Introduction

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. bartMachine was written for R; its engine is in C++, and this
toolbox calls the same engine from MATLAB and Octave through a MEX file. Models are built, and everything computed from them, by the same code as in
R: a model with a seed and a number of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and
prediction intervals, plots for checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich
et al. 2014), informed priors on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).

The toolbox puts that engine behind MATLAB functions, and runs in GNU Octave too. Data are numeric matrices, tables (MATLAB) or structs with a field
per column; columns of texts (cellstr, string, categorical) are factors. No other toolbox is needed.

Put the folder that holds `+bartmachine` on the path, and compile the MEX file once with `make`, which needs a C++17 compiler, and nothing else. In a
checkout of the repository the engine's sources are copied first: `python3 bindings/vendor.py matlab/engine`.

```
addpath('/path/to/bartMachine/matlab')
make
```

<!-- theory overview -->
# Overview of BART

BART is a Bayesian approach to nonparametric function estimation using regression trees. Regression trees rely on recursive binary partitioning of predictor space into a set of hyperrectangles in order to approximate some unknown function $f$. The predictor space has dimension equal to the number of variables, which we denote $p$. Tree-based regression models have an ability to flexibly fit interactions and nonlinearities. Models composed of sums of regression trees have an even greater ability than single trees to capture interactions and non-linearities as well as additive effects in $f$.

BART can be considered a sum-of-trees ensemble, with a novel estimation approach relying on a fully Bayesian probability model. Specifically, the BART model can be expressed as:

$$\begin{aligned}
\boldsymbol{Y}= f(\boldsymbol{X}) + \boldsymbol{\mathcal{E}}\approx \mathcal{T}_{1}^{\mathcal{M}}(\boldsymbol{X}) + \mathcal{T}_{2}^{\mathcal{M}}(\boldsymbol{X}) + \ldots + \mathcal{T}_{m}^{\mathcal{M}}(\boldsymbol{X}) + \boldsymbol{\mathcal{E}}, \quad\quad \boldsymbol{\mathcal{E}}\sim \mathcal{N}_{n}\left(\boldsymbol{0},\,\sigma^2\boldsymbol{I}_n\right),
\end{aligned}\tag{1}$$

where $\boldsymbol{Y}$ is the $n \times 1$ vector of responses, $\boldsymbol{X}$ is the $n \times p$ design matrix (the predictors column-joined) and $\boldsymbol{\mathcal{E}}$ is the $n \times 1$ vector of noise. Here we have $m$ distinct regression trees, each composed of a tree structure, denoted by $\mathcal{T}_{}$, and the parameters at the terminal nodes (also called leaves), denoted by $\mathcal{M}$. The two together, denoted as $\mathcal{T}_{}^{\mathcal{M}}$ represents an entire tree with both its structure and set of leaf parameters.

The structure of a given tree $\mathcal{T}_{t}$ includes information on how any observation recurses down the tree. For each nonterminal (internal) node of the tree, there is a "splitting rule" taking the form $\boldsymbol{x}_j < c$, which consists of the "splitting variable" $\boldsymbol{x}_j$ and the "splitting value" $c$. An observation moves to the left child node if the condition set by the splitting rule is satisfied (and it moves to the right child node otherwise). The process continues until a terminal node is reached. Then, the observation receives the leaf value of the terminal node. We denote the set of the tree's leaf parameters as $\mathcal{M}_t = \{\mu_{t,1}, \mu_{t,2}, \ldots, \mu_{t_{b_t}}\}$ where $b_t$ is the number of terminal nodes for a given tree. The observation's predicted value is then the sum of the $m$ leaf values arrived at by recursing down all $m$ trees.

BART can be distinguished from other ensemble-of-trees models due to its underlying probability model. As a Bayesian model, BART consists of a set of priors for the structure and the leaf parameters and a likelihood for data in the terminal nodes. The aim of the priors is to provide regularization, preventing any single regression tree from dominating the total fit.

We provide an overview of the BART priors and likelihood and then discuss how draws from the posterior distribution are made. A more complete exposition can be found in Chipman, George, and McCulloch (2010).

## Priors and Likelihood

The prior for the BART model has three components: (1) the tree structure itself, (2) the leaf parameters given the tree structure, and (3) the error variance $\sigma^2$ which is independent of the tree structure and leaf parameters

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{1}^{\mathcal{M}},\ldots,\mathcal{T}_{m}^{\mathcal{M}}, \sigma^2\right) &=& \left[\prod_{t}\mathbb{P}\left(\mathcal{T}_{t}^{\mathcal{M}}\right)\right]\mathbb{P}\left(\sigma^2\right) 
   = \left[\prod_{t}\mathbb{P}\left(\mathcal{M}_t~|~\mathcal{T}_{t}\right)\mathbb{P}\left(\mathcal{T}_{t}\right)\right]\mathbb{P}\left(\sigma^2\right)  \\
&=& \left[\prod_{t}\prod_{\ell}\mathbb{P}\left( \mu_{t,\ell}~|~\mathcal{T}_{t}\right)\mathbb{P}\left(\mathcal{T}_{t}\right)\right]\mathbb{P}\left(\sigma^2\right),
\end{aligned}$$

where the last equality follows from an additional assumption of conditional independence of the leaf parameters given the tree's structure.

We first describe $\mathbb{P}\left(\mathcal{T}_{t}\right)$, the component of the prior which affects the locations of nodes within the tree. Node depth is defined as distance from the root. Thus, the root itself has depth 0, its first child node has depth 1, etc. Nodes at depth $d$ are nonterminal with prior probability $\alpha(1+d)^{-\beta}$ where $\alpha \in (0,1)$ and $\beta \in [0, \infty]$. This component of the tree structure prior has the ability to enforce shallow tree structures, thereby limiting complexity of any single tree and resulting in more model regularization. Default values for these hyperparameters of $\alpha = 0.95$ and $\beta = 2$ are recommended by Chipman, George, and McCulloch (2010).

For nonterminal nodes, splitting rules occur in two parts. First, the predictor is randomly selected to serve as the splitting variable. In the original formulation, each available predictor is equally likely to be chosen from a discrete uniform distribution with probability that each variable is selected with probability $1/p$. This is relaxed in our implementation to allow for a generalized Bernoulli distribution where the user specifies $p_1, p_2, \ldots, p_p$ (such that $\sum_{j=1}^p p_j = 1$), where each denotes the probability of the $j$th variable being selected a priori. See Section *Informed Prior Information on Covariates* on the covariate prior feature for further details; since version 2.3.0 these probabilities are by default themselves drawn from the sparse Dirichlet prior of Linero (2018), with these values as its mean. Additionally, note that "structural zeroes," variables that do not have any valid split values, are assigned probability zero in the implementation (see Appendix *Grow Proposal* for details). Once the splitting variable is chosen, the splitting value is chosen from the multiset (the non-unique set) of available values at the node via the discrete uniform distribution.

We now describe the prior component $\mathbb{P}\left(\mathcal{M}_t~|~\mathcal{T}_{t}\right)$ which controls the leaf parameters. Given a tree with a set of terminal nodes, each terminal node (or leaf) has a continuous parameter (the leaf parameter) representing the "best guess" of the response in this partition of predictor space. This parameter is the fitted value assigned to any observation that lands in that node. The prior on each of the leaf parameters is given as: $\mu_\ell ~{\buildrel \text{iid} \over \sim}~\mathcal{N}\left(\mu_\mu / m,\,\sigma^2_\mu\right)$. The expectation, $\mu_\mu$, is picked to be the range center, $(y_{\text{min}} + y_{\text{max}}) / 2$. The range center can be affected by outliers. If this is a concern, the user can log-transform or windsorize the response before model construction.

The variance hyperparameter $\sigma^2_\mu$ is empirically chosen so that the range center plus or minus $k = 2$ variances cover 95% of the provided response values in the training set (where $k=2$ corresponding to 95% coverage is only by default and can be customized). Thus, since there are $m$ trees, we then choose $\sigma_\mu$ such that $m \mu_\mu - k\sqrt{m} \sigma_\mu = y_{\text{min}}$ and $m \mu_\mu + k\sqrt{m} \sigma_\mu = y_{\text{max}}$. The aim of this prior is to provide model regularization by shrinking the leaf parameters towards the center of the distribution of the response. The larger the value of $k$, the smaller the value of $\sigma^2_\mu$, resulting in more model regularization.

The final prior is on the error variance and is chosen to be $\sigma^2\sim \text{InvGamma}\left(\nu / 2,\,\nu\lambda / 2\right)$. $\lambda$ is determined from the data so that there is a $q = 90\%$ a priori chance (by default) that the BART model will improve upon the RMSE from an ordinary least squares regression. Therefore, the majority of the prior probability mass lies below the RMSE from least squares regression. Additionally, this prior limits the probability mass placed on small values of $\sigma^2$ to prevent overfitting. Thus, the higher the value of $q$, the larger the values of the sampled $\sigma^2$'s, resulting in more model regularization.

Note that the adjustable hyperparameters are $\alpha$, $\beta$, $k$, $\nu$ and $q$. Additionally, $m$, the number of trees, must be chosen. Default values generally provide good performance, but optimal tuning can be achieved automatically via cross-validation, a feature implemented and described in Section *Model Building*.

Along with a set of priors, BART specifies the likelihood of responses in the terminal nodes. They are assumed a priori normal with the mean being the "best guess" in the leaf at the moment (i.e., in the current MCMC iteration) and variance being the best guess of the variance at the moment, $y_\ell \sim \mathcal{N}\left(\mu_\ell,\,\sigma^2\right)$.

## Posterior Distribution and Prediction

A Metropolis-within-Gibbs sampler (Geman and Geman 1984; Hastings 1970) is employed to generate draws from the posterior distribution of $\mathbb{P}(\mathcal{T}_{1}^{\mathcal{M}}, \ldots, \mathcal{T}_{m}^{\mathcal{M}}, \sigma^2~|~\boldsymbol{y})$. A key feature of this sampler for BART is to employ a form of "Bayesian backfitting" (Hastie and Tibshirani 2000) where the $j$th tree is fit iteratively, holding all other $m-1$ trees constant by exposing only the residual response that remains unfitted:

$$\begin{aligned}
\boldsymbol{R}_{-j} := \boldsymbol{y}- \sum_{t \neq j} \mathcal{T}_{t}^{\mathcal{M}}(\boldsymbol{X}).
\end{aligned}\tag{2}$$

The sampler,

$$\begin{aligned}
1: && \mathcal{T}_{1} ~|~ \boldsymbol{R}_{-1}, \sigma^2\\ \nonumber
2: && \mathcal{M}_1 ~|~ \mathcal{T}_{1}, \boldsymbol{R}_{-1}, \sigma^2\\ \nonumber
3: && \mathcal{T}_{2} ~|~ \boldsymbol{R}_{-2}, \sigma^2\\ \nonumber
4: && \mathcal{M}_2 ~|~ \mathcal{T}_{2}, \boldsymbol{R}_{-2}, \sigma^2\\  \nonumber
\vdots &&  \\\nonumber
2m -1: && \mathcal{T}_{m} ~|~ \boldsymbol{R}_{-m}, \sigma^2\\\nonumber
2m: && \mathcal{M}_m ~|~ \mathcal{T}_{m}, \boldsymbol{R}_{-m}, \sigma^2\\ \nonumber
2m + 1: && ~\,\sigma^2~|~ \mathcal{T}_{1}, \mathcal{M}_1, \ldots, \mathcal{T}_{m}, \mathcal{M}_m, \boldsymbol{\mathcal{E}}, \nonumber
\end{aligned}\tag{3}$$

proceeds by first proposing a change to the first tree's structure $\mathcal{T}_{}$ which is accepted or rejected via a Metropolis-Hastings step. Note that sampling from the posterior of the tree structure does not depend on the leaf parameters, as they can be analytically integrated out of the computation (see Appendix  *Grow Proposal*). Given the tree structure, samples from the posterior of the $b$ leaf parameters $\mathcal{M}_1 := \left\{\mu_1, \ldots, \mu_b\right\}$ are then drawn. This procedure progresses iteratively for each tree, using the updated set of partial residuals $\boldsymbol{R}_{-j}$. Finally, conditional on the updated set of tree structures and leaf parameters, a draw from the posterior of $\sigma^2$ is made based on the full model residuals $\boldsymbol{\mathcal{E}}:= \boldsymbol{y}- \sum_{t = 1}^m \mathcal{T}_{t}^{\mathcal{M}}(\boldsymbol{X})$.

Within a given terminal node, since both the prior and likelihood are normally distributed, the posterior of each of the leaf parameters in $\mathcal{M}$ is conjugate normal with its mean being a weighted combination of the likelihood and prior parameters (lines $2,~4, \ldots, 2m$ in Equation set (3)). Due to the normal-inverse-gamma conjugacy, the posterior of $\sigma^2$ is inverse gamma as well (line $2m+1$ in Equation set (3)). The complete expressions for these posteriors can be found in Gelman et al. (2004).

Lines $1,~3,\ldots,~2m-1$ in Equation set (3) rely on Metropolis-Hastings draws from the posterior of the tree distributions. These involve introducing small perturbations to the tree structure: growing a terminal node by adding two child nodes, pruning two child nodes (rendering their parent node terminal), or changing a split rule. We denote the three possible tree alterations as: GROW, PRUNE, and CHANGE.[^1] The mathematics associated with the Metropolis-Hastings step are tedious. Appendix *Sampling to Modify Tree Structure* contains the explicit calculations. Once again, over many MCMC iterations, trees evolve to capture the fit left currently unexplained.

Pratola et al. (2013) argue that a CHANGE step is unnecessary for sufficient mixing of the Gibbs sampler. While we too observed this to be true for estimates of the posterior means, we found that omitting CHANGE can negatively impact the variable inclusion proportions (the feature introduced in Section *Variable Importance*). As a result, we implement a modified CHANGE step where we only propose new splits for nodes that are singly internal. These are nodes where both children nodes are terminal nodes (details are given in Appendix *Change Proposal*). After a singly internal node is selected we (1) select a new split attribute from the set of available predictors and (2) select a new split value from the multiset of available values (these two uniform splitting rules were explained in detail previously). We emphasize that the CHANGE step does not alter the tree structure.

All $2m+1$ steps represent a *single* Gibbs iteration. We have observed that generally no more than 1,000 iterations are needed as "burn-in" (the default package setting is 250). See Section *Assumption Checking* for the use of convergence diagnostics. An additional 1,000 iterations are usually sufficient to serve as draws from the posterior for $f(\boldsymbol{x})$. A single predicted value $\hat{f}(\boldsymbol{x})$ can be obtained by taking the average of the posterior values and a quantile estimate can be obtained by computing the appropriate quantile of the posterior values. Additional features of the posterior distribution will be discussed in Section *Fitting and Checking a Regression Model*.

## BART for Classification

BART can easily be modified to handle classification problems for categorical response variables. In Chipman, George, and McCulloch (2010), only binary outcomes were explored but recent work has extended BART to the multiclass problem (Kindo, Wang, and Peña 2016). Since version 2.3.0 our implementation handles more than two classes as well (Section *More than Two Classes*); this section describes the binary case.

For the binary classification problem (coded with outcomes "0" and "1"), we assume a probit model,

$$\begin{aligned}
\mathbb{P}\left(Y = 1~|~\boldsymbol{X}\right) = \Phi\left(\mathcal{T}_{1}^{\mathcal{M}}(\boldsymbol{X}) + \mathcal{T}_{2}^{\mathcal{M}}(\boldsymbol{X}) + \ldots + \mathcal{T}_{m}^{\mathcal{M}}(\boldsymbol{X})\right),
\end{aligned}$$

where $\Phi$ denotes the cumulative density function of the standard normal distribution. In this formulation, the sum-of-trees model serves as an estimate of the conditional probit at $\boldsymbol{x}$ which can be easily transformed into a conditional probability estimate of $Y=1$.

In the classification setting, the prior on $\sigma^2$ is not needed as the model assumes $\sigma^2=1$. The prior on the tree structure remains the same as in the regression setting and a few minor modifications are required for the prior on the leaf parameters.

Sampling from the posterior distribution is again obtained via Gibbs sampling in combination with a Metropolis-Hastings step outlined in Section *Posterior Distribution and Prediction*. Following the data augmentation approach of Albert and Chib (1993), an additional vector of latent variables $\boldsymbol{Z}$ is introduced into the Gibbs sampler. Then, a new step is created in the Gibbs sampler where draws of $\boldsymbol{Z}\,|\,\boldsymbol{y}$ are obtained by conditioning on the sum-of-trees model:

$$\begin{aligned}
Z_i~|~y_i=1 &\sim& \text{max}\left\{N\left(\sum_t \mathcal{T}_{t}^{\mathcal{M}}\left(\boldsymbol{X}\right),1\right), \,0\right\} ~~\text{and}~~\\
Z_i~|~y_i = 0  &\sim& \text{min}\left\{N\left(\sum_t \mathcal{T}_{t}^{\mathcal{M}}\left(\boldsymbol{X}\right),1\right), \,0\right\}.
\end{aligned}$$

Next, $\boldsymbol{Z}$ is used as the response vector instead of $\boldsymbol{y}$ in all steps of Equation (3).

Upon obtaining a sufficient number of samples from the posterior, inferences can be made using the posterior distribution of conditional probabilities and classification can be undertaken by applying a threshold to the averages (or another summary) of these posterior probabilities. The relevant classification features of **bartMachine** are discussed in Section *sec:classification_features*.
<!-- end theory overview -->

# How bartMachine works

## Speed improvements and parallelization

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options decide this:

- `'NumChains'`, an option of the model, the number of chains. Each runs its own burn-in of `'NumBurnIn'` iterations and then draws
  `NumSamples / NumChains` (rounded up) posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is
  a chain per core unless `num_chains` is set.
- `'NumThreads'`, the number of threads of the engine, an option of every call that computes (by default the number of processors). It does not change
  any result: with a `'Seed'` and `'NumChains'`, a model is the same for every number of threads and on every machine.

R's `mem_cache_for_speed` is not an option of the engine, which no longer needs it. A machine that runs several programs with bartMachine at once
should give each of them a thread or two.

## Missing data in bartMachine

R's vignette describes here how the engine incorporates missing values into the trees, by Missing Incorporated in Attributes (Twala, Jones and Hand
2008): a splitting rule also sends the missing values of its predictor to the left or to the right, or splits on whether the value is missing, and
indicators of missingness can be added as predictors. *Incorporating missing data* below shows it.

## Variable selection by permutation

R's vignette also describes here the selection of variables by permutation (Bleich et al. 2014), which compares the inclusion proportions of the
predictors with their null distribution from models of permuted responses. *Selecting variables* below shows it, with its three rules.

# Fitting and checking a regression model

We illustrate the toolbox with real and simulated data, first for regression.

## Computing parameters

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
`'NumChains', 4` where R leaves it to the number of cores, and the seeds that R gives; the models that R's functions build with one chain (the models
of the folds of cross-validation for regression, and the models of permuted responses for variable selection) get `'NumChains', 1`. The models whose
summary is printed, and those whose predictions are checked with models of folds, instead have a chain per thread on four threads (`'NumThreads', 4`),
which is the same model, as R's summary mentions the chains only when they were set, and the models of the folds have one chain only when they were
not.

Ctrl+C stops every long call, and a `'Progress'` function can report on it, or stop it by returning false. A model is a handle object; its trees are
kept by the engine and freed by `delete(model)` or when the model is cleared.

The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that
every language reads the same numbers); those that R simulates were drawn there with R's random numbers, which no other language has. `readCsv` reads
them into a struct with a field per column: a column whose values are all numbers is numeric, with NaN for an empty field; the others are cellstr
columns, factors for the toolbox, with '' for an empty field.

The following sections use a dataset of $n = 201$ automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's `na.omit()` does, and separate the predictors
from the response:

<!-- helper -->
```matlab
DATA = fullfile('..', '..', 'bindings', 'vignette', 'data');   % from matlab/doc
global VIGNETTE_NUMBERS
VIGNETTE_NUMBERS = struct();   % the numbers that check_vignette.py compares with R's: check(line of R's block, name, values)
```

```matlab
automobile = completeRows(readCsv(fullfile(DATA, 'automobile.csv')));
[X, y] = withoutField(automobile, 'log_price');
fprintf('toolbox %s, engine %s; %d cars, %d columns\n', bartmachine.version(), bartmachine.engineVersion(), numel(y), numel(fieldnames(X)));
```

After leaving out rows, a factor may lose levels: R drops them, and the toolbox takes the levels of a factor from its values, so that the model has 41
features, as in R.

## Model building

The default hyperparameters follow Chipman, George and McCulloch (2010): $m = 50$ trees, $\alpha = 0.95$, $\beta = 2$, $k = 2$, $q = 0.9$, $\nu = 3$,
and GROW / PRUNE / CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally
important *a priori*. `bartmachine.defaultOptions()` lists them all. A default model:

```matlab
bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumThreads', 4);
```

The model is for regression because the response is numeric. `disp(model)` (or typing its name) shows R's summary of a model (what R prints for
`bart_machine`), line for line, from the engine, and `summary(model)` returns it as text; `showSummary` prints it:

```matlab
showSummary(bart_machine, 638);
```

<!-- R: 638 -->

Line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to build
the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of $\sigma^2$ is based,
line 7 the model's estimate of $\sigma^2$, the average of its draws, and line 8 the largest split $\hat{R}$ of $f(x)$ at 50 training rows across the
four chains: values above 1.01 suggest that the chains have not converged to the same distribution (see *Multiple chains* below). Then come in-sample
statistics and tests of the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for
caution with what relies on the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. `bartmachine.kFoldCv` gives the out-of-fold predictions of $k$-fold cross-validation, for
every point of a grid of hyperparameters (here one point, the defaults); R's `k_fold_cv` adds the errors, which `errorsOf` computes as R does. The
folds are drawn from the seed, as in R. For regression, the models of the folds have one chain each, as in R:

```matlab
cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 1);
oos = errorsOf(y, cv.Predictions(:, 1));
fprintf('%.6f ', cv.Predictions(1:7, 1)); fprintf('...\n');
fprintf('L1_err %.7g, L2_err %.7g, rmse %.7g, PseudoRsq %.7g\n', oos.L1_err, oos.L2_err, oos.rmse, oos.PseudoRsq);
check(694, 'y_hat', cv.Predictions(:, 1)); check(694, 'L1_err', oos.L1_err); check(694, 'L2_err', oos.L2_err);
check(694, 'rmse', oos.rmse); check(694, 'PseudoRsq', oos.PseudoRsq);
```

<!-- R: 694 -->

The pseudo-$R^2$ is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller). Folds can
also be given, as `'FoldsVec'` (the fold of every row).

How does the number of trees $m$ change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to
5,000 and 200 random splits of the data, which takes about an hour on ten cores. `bartmachine.rmseByNumTrees` is the same function; this page runs it
with its defaults (up to 200 trees, 4 replicates), with R's settings for these models:

```matlab
rmses = bartmachine.rmseByNumTrees(X, y, [], 'Seed', 1, 'NumChains', 4);
bartmachine.plot(rmses);
```

The error falls quickly up to about $m = 50$ and only slowly after that: in R's figure, with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$. `bartmachine.kFoldCv` takes the points of
the grid, as a struct array, which pairs $\nu$ with $q$; the rest is a few lines (`cvModel`, which fits the winner with `bartmachine.bartMachine`).
The grid has R's order, in which $m$ changes fastest, as ties go to the first point; the models of the folds have one chain, the final model four.
Points that differ only in $(\nu, q)$ share the models of their folds, whose draws are reweighted by the ratio of the priors of $\sigma^2$, as in R:

```matlab
[bart_machine_cv, best, cvStats] = cvModel(X, y);
fprintf('the winner: k = %g, nu = %g, q = %g, m = %d\n', best.K, best.Nu, best.Q, best.NumTrees);
check(780, 'k', best.K); check(780, 'nu', best.Nu); check(780, 'q', best.Q); check(780, 'num_trees', best.NumTrees);
```

<!-- R: 780 -->

The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):

```matlab
cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 1, 'K', 2, 'Nu', 3, 'Q', 0.99, 'NumTrees', 200);
oos = errorsOf(y, cv.Predictions(:, 1));
fprintf('L1_err %.7g, L2_err %.7g, rmse %.7g, PseudoRsq %.7g\n', oos.L1_err, oos.L2_err, oos.rmse, oos.PseudoRsq);
check(804, 'L1_err', oos.L1_err); check(804, 'L2_err', oos.L2_err); check(804, 'rmse', oos.rmse); check(804, 'PseudoRsq', oos.PseudoRsq);
```

<!-- R: 804 -->

The hyperparameter $\alpha$ of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5,
which favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of $\alpha$ (the columns of `cvStats` are $k$,
$\nu$, $q$, $m$, $\alpha$ and the RMSE) shows that the default wins:

```matlab
[~, ~, cvStatsAlpha] = cvModel(X, y, [0.5 0.95]);
minima = [min(cvStatsAlpha(cvStatsAlpha(:, 5) == 0.5, 6)), min(cvStatsAlpha(cvStatsAlpha(:, 5) == 0.95, 6))];
fprintf('alpha 0.5: %.7f   alpha 0.95: %.7f\n', minima);
check(819, 'min_oos_error', minima);
```

<!-- R: 819 -->

R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = TRUE` draws $k$ along with the trees, so that one model averages over it. The toolbox has the option `'SampleK'` of
`bartmachine.bartMachine` (by default on for classification only), and `bartmachine.bartMachineCV` has the searches.

Predictions are made with `predict`. For the first seven automobiles:

```matlab
yHat = predict(bart_machine_cv, rowsOf(X, 1:7));
fprintf('%.6f ', yHat); fprintf('\n');
check(890, 'y_hat', yHat);
```

<!-- R: 890 -->

## Assumption checking

BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The toolbox has a check for each assumption about the noise, with R's names: `checkAssumptionErrorNormality`,
`checkAssumptionHomoskedasticity` and `checkAssumptionIndependence`. For the sampler see *Convergence of the sampler* below. This section takes the
three in turn on the model of the automobile data. (Whether a linear model would have been enough is a question about the linear model, not an
assumption of BART: see *Is a linear model enough?*, in *Tests*.)

### Mean-zero and normal noise

`checkAssumptionErrorNormality` tests the residuals in two ways: the Shapiro-Wilk test of normality, and the $t$-test of a mean of zero, which is the
one in the model's summary. Its result has the tests, and it draws the normal QQ-plot of the residuals, as R does (`'Plot', false` leaves it out).

```matlab
normality = checkAssumptionErrorNormality(bart_machine_cv);
t = normality.Table;
disp(t);
tableRows = @(byColumn) byColumn(~isnan(byColumn))';   % row by row, without the degrees of freedom of the tests that have none
check(921, 'table', tableRows([t.statistic, t.p_value, t.n]'));
```
<!-- R: 921 -->

The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's `qqline` does.

### Constant variance

`checkAssumptionHomoskedasticity` takes the training data, which a model does not keep, and tests in three ways whether the noise has the same
variance everywhere. It draws the residuals against the fitted values:

```matlab
variance = checkAssumptionHomoskedasticity(bart_machine_cv, X, 'Seed', 1);
t = variance.Table;
disp(t);
check(981, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 981 -->

`df` is the number of linearly independent predictors after the factors are made dummies for the first test, and 2 for the second. The spread of the
residuals should not change with the fitted values, and here it does not visibly. A plot shows a fan plainly, but not every kind of non-constant
variance. The three tests each look for a different kind:

- `breusch_pagan`, Koenker's (1981) studentized form of the Breusch-Pagan test: $nR^2$ of the least-squares regression of the squared residuals on the
  predictors, which has a $\chi^2$ distribution with as many degrees of freedom as linearly independent predictors under constant variance. It sees
  variance that changes linearly with the predictors, and is robust to non-normal noise.
- `white`, the special form of White's (1980) test: the same with the fitted values and their squares in place of the predictors. It sees variance
  that follows the mean, as a fan does.
- `bart`, a permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-$R^2$, with the same model fitted to
  permuted squared residuals, as the test of all covariates does (see *Does a variable matter?*). It sees variance that depends on the predictors in
  any way, also on a predictor that is not in the mean, at the cost of `'NumPermutations'` short fits.

On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.

The tests use the model's in-sample residuals. Residuals of models of the other folds, `'Residuals', 'out_of_fold'`, seem the better choice, as those
in the sample are shrunk toward zero, but a study of the error rates (`calibration/heteroskedasticity/` in the repository) showed the opposite: under
constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of
the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not.
The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find
variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.

The shares of rejections at the 5% level, by Breusch-Pagan / White / BART:

- constant variance, which should give about 5%, with in-sample residuals: 5.5 / 5.0 / 4.0% with $n = 200$, and 3.0 / 4.0 / 2.5% with $n = 500$;
- the same with out-of-fold residuals: 9.5 / 8.0 / 12.5% with $n = 200$, and 5.0 / 6.0 / 5.5% with $n = 500$;
- a fan, $\sigma = 0.05 + 2.5x_1^2$: 100 / 99 / 90% with $n = 200$, and 100 / 100 / 100% with $n = 500$;
- linear in $x_1$, $\sigma = 0.5 + x_1$: 97 / 87 / 47% with $n = 200$, and 100 / 100 / 61% with $n = 500$;
- U-shaped in $x_1$, $\sigma = 0.2 + 2|x_1 - 0.5|$: 10 / 74 / 59% with $n = 200$, and 8 / 98 / 89% with $n = 500$;
- U-shaped in $x_3$, which is not in the mean, $\sigma = 0.2 + 2|x_3 - 0.5|$: 10 / 4 / 69% with $n = 200$, and 7 / 4 / 89% with $n = 500$.

The mean of these data is $5x_1 + 3x_2$ with $x_1, x_2, x_3$ uniform, the models have the default settings and one chain, and the BART test has 39
permutations. There were 200 data sets for each $n$ under constant variance, and 100 for each design and $n$ otherwise; the other designs have
in-sample residuals.

Choosing `'Heteroskedastic', true` because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when $n$ is small. Since the heteroskedastic model contains the model with one $\sigma^2$, fitting it whenever prediction intervals
matter is a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.

### Independence of the rows

BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. `checkAssumptionIndependence` takes three kinds, each with a value per training row:

- `'Order'`, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the
  Durbin-Watson statistic (Durbin and Watson 1950);
- `'Groups'`, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The statistic
  is the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups;
- `'Coordinates'`, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).

For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
(`calibration/independence/` in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
out.

R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The toolbox draws nothing here: `checkAssumptionIndependence` gives the tests and the residuals.

The automobile data have no order, but cars of the same body style could share something that the predictors miss:

```matlab
byBodyStyle = checkAssumptionIndependence(bart_machine_cv, 'Groups', X.body_style, 'Seed', 1);
t = byBodyStyle.Table;
disp(t);
check(1119, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1119 -->

There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:

```matlab
schools = readCsv(fullfile(DATA, 'independence_groups.csv'));
X_students = rmfield(schools, {'school', 'score'});
students = bartmachine.bartMachine(X_students, schools.score, 'Seed', 7, 'NumChains', 1);
bySchool = checkAssumptionIndependence(students, 'Groups', schools.school, 'Seed', 7);
t = bySchool.Table;
disp(t);
check(1133, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1133 -->

Both tests reject, each with the smallest $p$ value its permutations allow. The remedy is a random intercept for each school (`'RandomIntercepts'`),
which needs the school as a column of the training data. On every fifth student, held out, it predicts much better:

```matlab
heldIn = mod((1:300)', 5) ~= 0;
training = rowsOf(schools, heldIn);
newStudents = rowsOf(schools, ~heldIn);
plainS = bartmachine.bartMachine(rowsOf(X_students, heldIn), training.score, 'Seed', 7, 'NumChains', 1);
interceptS = bartmachine.bartMachineExtended(rmfield(training, 'score'), training.score, 'RandomIntercepts', 'school', 'Seed', 7, 'NumChains', 1);
plainErrors = errorsOf(newStudents.score, predict(plainS, rowsOf(X_students, ~heldIn)));
interceptPrediction = predict(interceptS, rmfield(newStudents, 'score'));
interceptErrors = errorsOf(newStudents.score, interceptPrediction.mean);
fprintf('out-of-sample RMSE: plain %.3f, random intercepts %.3f\n', plainErrors.rmse, interceptErrors.rmse);
check(1155, 'rmse', [plainErrors.rmse, interceptErrors.rmse]);
```
<!-- R: 1155 -->

The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:

```matlab
[X_days, ozone] = withoutField(readCsv(fullfile(DATA, 'independence_order.csv')), 'ozone');
dayModel = bartmachine.bartMachine(X_days, ozone, 'Seed', 8, 'NumChains', 1);
byDay = checkAssumptionIndependence(dayModel, 'Order', 1:200, 'Seed', 8);
t = byDay.Table;
disp(t);
check(1176, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1176 -->

And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:

```matlab
landPlots = readCsv(fullfile(DATA, 'independence_coordinates.csv'));
land = bartmachine.bartMachine(rmfield(landPlots, {'east', 'north', 'yield'}), landPlots.yield, 'Seed', 8, 'NumChains', 1);
byPlace = checkAssumptionIndependence(land, 'Coordinates', [landPlots.east, landPlots.north], 'Seed', 8);
t = byPlace.Table;
disp(t);
check(1191, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1191 -->

Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
a drift or a surface; bartMachine has no model of autocorrelated noise.


## Convergence of the sampler

BART also needs its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots, and so does `plotConvergenceDiagnostics`: the
draws of $\sigma^2$ by iteration (top left: the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band), the
share of accepted Metropolis-Hastings proposals in each iteration (top right), and the average number of nodes and the average depth of the trees in
each kept draw (bottom):

```matlab
plotConvergenceDiagnostics(bart_machine_cv);
```

Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.

### Multiple chains

`'NumChains'` sets the number of chains. Each has its own burn-in of `'NumBurnIn'` iterations and draws `NumSamples / NumChains` (rounded up) samples,
which are pooled. With `'DispersedStarts', true`, each chain starts from trees drawn from the tree prior instead of from stumps, so that the chains
start in different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al. (2024) show
that the number of iterations the BART sampler needs to reach the region of high posterior probability grows with $n$, and that splitting a fixed
budget of draws among several chains lowers the RMSE and improves the coverage of credible intervals.

We illustrate with the Friedman function (equation (6) below) with $n = 500$ and $p = 10$ predictors, five of which are noise (drawn by R with
`set.seed(12)`). `convergence` gives the rank-normalized split $\hat{R}$ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the
draws of $\sigma^2$:

```matlab
[X_fr, y_fr] = withoutField(readCsv(fullfile(DATA, 'friedman_chains.csv')), 'y');
bart_machine_fr = bartmachine.bartMachine(X_fr, y_fr, 'NumChains', 4, 'DispersedStarts', true, 'Seed', 1);
c = convergence(bart_machine_fr);
fprintf('4 chains of %d post burn-in draws each\nsigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f\n', bart_machine_fr.NumSamples / 4, ...
        c.Rhat, c.EssBulk, c.EssTail);
check(1321, 'sigsq_rhat', c.Rhat); check(1321, 'sigsq_ess_bulk', c.EssBulk); check(1321, 'sigsq_ess_tail', c.EssTail);
```

<!-- R: 1321 -->

`bartMachineConvergenceDiagnostics`, R's `bart_machine_convergence_diagnostics`, computes the same for the number of leaves of the sum of trees in
each iteration and for the posterior draws of $f(\mathbf{x})$ at 50 evenly spaced training rows (from the training data, which a model does not keep),
and for each quantity the largest Geweke $|z|$ over the chains, a within-chain test that compares the mean of the first 10% of a chain's draws with
the mean of its last 50%, and so works even with a single chain. Its text is R's `print()` of them:

```matlab
diagnosticsFr = bartMachineConvergenceDiagnostics(bart_machine_fr, X_fr);
disp(diagnosticsFr);
frResults = diagnosticsFr.Results;
frLeaves = frResults.quantity == 2;
check(1321, 'num_leaves', [frResults.rhat(frLeaves), frResults.ess_bulk(frLeaves), frResults.ess_tail(frLeaves)]);
check(1321, 'f_x_max_rhat', max(frResults.rhat(frResults.quantity == 3)));
```

<!-- R: 1321 -->

Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so $\hat{R}$ is often
above 1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error
on held-out data. The plot of the draws of $\sigma^2$ shows their slow descent in the first chain:

```matlab
plotConvergenceDiagnostics(bart_machine_fr);
```

Successive draws of a chain are strongly autocorrelated. With `'Thin', 20`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:

```matlab
bart_machine_thin = bartmachine.bartMachine(X_fr, y_fr, 'NumChains', 4, 'DispersedStarts', true, 'Thin', 20, 'Seed', 1);
c = convergence(bart_machine_thin);
fprintf('sigsq: rhat %.2f, ess_bulk %.2f, ess_tail %.2f\n', c.Rhat, c.EssBulk, c.EssTail);
check(1436, 'sigsq', [c.Rhat, c.EssBulk, c.EssTail]);
```

<!-- R: 1436 -->

The first two rows of its `bartMachineConvergenceDiagnostics`, as R's vignette shows them:

```matlab
diagnosticsThin = bartMachineConvergenceDiagnostics(bart_machine_thin, X_fr);
thinResults = diagnosticsThin.Results;
fprintf('             rhat ess_bulk ess_tail\n');
fprintf('sigsq       %5.2f %8.2f %8.2f\n', thinResults.rhat(1), thinResults.ess_bulk(1), thinResults.ess_tail(1));
fprintf('num_leaves  %5.2f %8.2f %8.2f\n', thinResults.rhat(2), thinResults.ess_bulk(2), thinResults.ess_tail(2));
check(1436, 'num_leaves', [thinResults.rhat(2), thinResults.ess_bulk(2), thinResults.ess_tail(2)]);
```

<!-- R: 1436 -->

The rows are $\sigma^2$ and the number of leaves. The $\hat{R}$ of the number of leaves fell from 1.29 to 1.05 and that of $\sigma^2$ stayed at about
1.17 (1.18 without thinning), and the effective sample sizes rose (from 16 and 11), with the same 1,000 draws. The chains still do not agree fully, so
thinning does not replace a longer burn-in. With `'NumWarmStart', 5`, the first 5 burn-in iterations instead draw every tree from the root down,
scoring the split values of all predictors (He and Hahn 2023), which can be a much faster way to a good start.

## Building in the background

Long chains on a large data set can take minutes or hours. The engine can run them on threads of its own, so MATLAB need not wait for the model: you
can see how far it is, end it early once there are enough draws, or do something else in the meantime. These are the functions for it, in the order in
which you may need them:

- `bartmachine.bartMachine` with `'Wait', false` starts the chains and returns at once.
- `bartMachineProgress` tells how many draws there are, how long the rest will take and how well the chains agree so far.
- `bartMachineWatch` plots the draws and renews the plot until the build has ended.
- `bartMachineStop` ends the chains early and keeps their draws.
- `bartMachineWait` waits for the end and returns the model.

We build the same model of the automobile data twice: once we let it end by itself, and once we stop it by hand. With `'Thin', 100` each chain runs
for 100,250 iterations, which gives us some seconds to watch.

### A natural end

The call returns after a moment, long before the draws are made:

```matlab
start = @() bartmachine.bartMachine(X, y, 'NumSamples', 4000, 'Thin', 100, 'NumChains', 4, 'Seed', 1, 'Wait', false);
naturalBuild = start();
```

`bartMachineProgress` can be called at any time. Here we look every two seconds until the chains are done:

```matlab
done = false;
while ~done
    pause(2);   % ... do something else ...
    now_ = bartMachineProgress(naturalBuild);   % now_.Progress, now_.NumSamplesCompleted, now_.Convergence, ...; 'Verbose', true prints R's message
    done = now_.Done;
end
```

The build also has a text for each look, the one that R prints. These were R's first and last:

```
833 / 4000 draws after the burn-in, 21.1% of the iterations in 2 seconds.
Estimated time until completion: 8 seconds.
Split R-hat (ESS): f(x) 1.036 (177), sigma^2 1.025 (269); 4 chains of 201 draws.
Sampling error of the mean prediction: 0.000047 of the variance of y (4 chains).
...
4000 / 4000 draws after the burn-in, 100% of the iterations in 10 seconds (done).
Split R-hat (ESS): f(x) 1.009 (867), sigma^2 1.005 (1188); 4 chains of 1000 draws.
Sampling error of the mean prediction: 0.0000076 of the variance of y (4 chains).
```

What a start in the background returns is not yet a model: the fitted values and errors are calculated from all the draws, so there is nothing to
predict with before `bartMachineWait` has given the model. Instead of looking again and again, we could have called it at once. If you interrupt it,
only the waiting ends: the model is still being built.

```matlab
natural = bartMachineWait(naturalBuild);
```

### Convergence in the meantime

The last two lines of each message are about the draws made after the burn-in so far. The first gives the split $\hat{R}$ and the effective sample
size (ESS) of *Multiple chains*, with the same number of draws from every chain: for $f(\mathbf{x})$ at 50 training rows, of which it shows the
largest $\hat{R}$ and the smallest ESS, and for $\sigma^2$. The second is the sampling error of the mean prediction. When the build is done, as in the
last message above, the $\hat{R}$ of $f(\mathbf{x})$ and the sampling error are those of the summary of the model. (While a long build runs, $\hat{R}$
is of at most 20,000 of its draws.)

```matlab
naturalValues = summaryValues(natural);
fprintf('rhat %.6e, sampling_error %.6e\n', naturalValues.rhat, naturalValues.sampling_error);
check(1553, 'rhat', naturalValues.rhat); check(1553, 'sampling_error', naturalValues.sampling_error);
```
<!-- R: 1553 -->

`bartMachineProgress` also returns these numbers. `bartMachineWatch` plots the draws of $\sigma^2$ so far and renews the plot every five seconds until
the build has ended:

```matlab
build = bartmachine.bartMachine(X, y, 'NumSamples', 4000, 'NumChains', 4, 'Seed', 1, 'Wait', false);
bartMachineWatch(build);
```

The figure is its last plot: $\sigma^2$ by iteration, one line per chain. The gray line marks the end of the burn-in, and the subtitle gives the
$\hat{R}$ and the effective sample size of the draws after it. While the chains run, the lines grow to the right. These chains are not thinned, so
their 1,000 draws each agree less well ($\hat{R}$ of $f(\mathbf{x})$ 1.31) than those of the model above, which are 100 iterations apart. Interrupting
the watching does not end the build.

These numbers only inform; nothing stops by itself. The sampling error does not see what is left of the burn-in. A small $\hat{R}$ does not prove
convergence, and a large one, which is common for BART, does not mean that the model predicts badly. In our study, rules that ended the burn-in by the
convergence of the chains hardly ever ended it except where the chains were already good after 250 iterations, and where they did not, the longer
burn-in made the predictions worse for one function and better for another (the [vignette on the
burn-in](https://kapelner.github.io/bartMachine/articles/burn-in.html), whose studies were run in R on the same engine, has the details). If you stop
when $\hat{R}$ looks good, that is optional stopping: the $\hat{R}$ of the stopped model is then too optimistic.

### A manual stop

The same model again, but now we do not have the patience:

```matlab
manualBuild = start();
pause(2);
bartMachineStop(manualBuild);
manual = bartMachineWait(manualBuild);
assert(manual.NumSamples > 0 && manual.NumSamples < 4000);
```

The draws made after the burn-in stay, the same number from every chain: those that are a little behind first catch up with the furthest one. Chains
that are less than half as far, such as those still waiting for a free core, are left out. A model that is stopped during the burn-in has no draws, so
`bartMachineWait` then gives an error.

### The two models

The model that ended by itself has all 4,000 draws. Here are their number, the $\hat{R}$ and the effective sample size of $\sigma^2$, and the error in
the training data:

```matlab
c = convergence(natural);
fprintf('draws %d, rhat %.2f, ess_bulk %.2f, rmse_train %.3f\n', natural.NumSamples, c.Rhat, c.EssBulk, naturalValues.rmse_train);
check(1622, 'natural', [natural.NumSamples, c.Rhat, c.EssBulk, naturalValues.rmse_train]);
```
<!-- R: 1622 -->

When R's vignette was made, the model that was stopped had 880 draws, about a fifth, an $\hat{R}$ of 1.02 and an effective sample size of 314, and the
same error in the training data. So its intervals are a little less precise. How many draws there are at a manual stop depends on how fast the
computer is and on when you stop, so this page does not print them. But a stopped model is not lost to reproducibility: it is exactly the one that a
run with that many draws gives.

```matlab
again = bartmachine.bartMachine(X, y, 'NumSamples', manual.NumSamples, 'Thin', 100, 'NumChains', manual.NumChains, 'Seed', 1);
same = isequal(predict(again, X), predict(manual, X));
fprintf('the same predictions: %d\n', same);
check(1646, 'same', same);
```
<!-- R: 1646 -->

Four more things are good to know:

- A model can be saved when `bartMachineWait` has returned it, not while it is built. The chains end with the program.
- The threads of the chains are those of the call that started them. Leave one or two cores free if you want to go on working in the meantime.
- Building in the background works for the other kinds of models too: responses with more than two classes, the cross-validation of hyperparameters
  and the models of *Models built on the fits*. If a model has several forests, a stop leaves all of them with the same draws. Where one step needs
  the result of another, a stop before the last step is an error, because there is nothing to use yet: the folds of a cross-validation come before the
  final model, and the propensity scores before the effects.
- Only `bartmachine.kFoldCv` cannot run in the background: it returns errors, not a model, and some of the folds alone would give none.

## Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of $f(\mathbf{x})$, and their quantiles are
*credible intervals* for the conditional expectation of $y$. *Prediction intervals* for a new response add the noise: given a posterior sample, a new
response is normal around its prediction with that sample's $\sigma^2$, so the posterior predictive distribution is a mixture of as many normal
distributions as there are samples, and the interval has its quantiles as ends. For the 100th automobile:

```matlab
ci = calcCredibleIntervals(bart_machine_cv, rowsOf(X, 100), 'ConfLevel', 0.95);
pi_ = calcPredictionIntervals(bart_machine_cv, rowsOf(X, 100), 'ConfLevel', 0.95);
fprintf('credible interval   %.2f %.2f\nprediction interval %.2f %.2f\n', ci, pi_);
check(1690, 'ci', ci); check(1698, 'pi', pi_);
```

<!-- R: 1690 1698 -->

Both return a matrix with a row per row of the data and its lower and upper ends. The prediction interval is wider, as it has the noise too.
`bartMachineGetPosterior` returns the draws themselves, a row per row of the data and a column per draw, from which any posterior summary can be
computed.

How often do the intervals contain their target? When $f$ is known this can be checked: a credible interval should be compared with the true
$f(\mathbf{x})$, a prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and
10,000 new observations (drawn by R with `set.seed(13)`):

```matlab
testData = readCsv(fullfile(DATA, 'friedman_intervals_test.csv'));
[X_test, y_test] = withoutField(testData, 'y');
[X_test, f_test] = withoutField(X_test, 'f');
ci = calcCredibleIntervals(bart_machine_fr, X_test);
pred = calcPredictionIntervals(bart_machine_fr, X_test);
coverage = [mean(ci(:, 1) <= f_test & f_test <= ci(:, 2)), mean(pred(:, 1) <= y_test & y_test <= pred(:, 2))];
fprintf('credible intervals that contain f(x): %.4f\nprediction intervals that contain y: %.4f\n', coverage);
check(1736, 'coverage', coverage(1)); check(1743, 'coverage', coverage(2));
```

<!-- R: 1736 1743 -->

The 95% credible intervals contain the true $f(\mathbf{x})$ for 97.33% of the new observations, and the 95% prediction intervals contain the new
response for 97.05%. The plots show the first 500 of them, against the true $f(\mathbf{x})$ and against $y$; a blue dot is a value inside its
interval, a red cross one outside:

```matlab
plotYVsYhat(bart_machine_fr, rowsOf(X_test, 1:500), f_test(1:500), 'Intervals', 'credible', 'InSample', false);
plotYVsYhat(bart_machine_fr, rowsOf(X_test, 1:500), y_test(1:500), 'Intervals', 'prediction', 'InSample', false);
```

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true $f(\mathbf{x})$ only 89% of the time for $n = 250$ and 85% for
$n = 1{,}000$; with four chains and the same number of draws, 97% for both. In R a model has one chain per core unless `num_chains` is set; in this
toolbox one per thread. Set `'NumChains', 4` or more whenever intervals matter; the chains do not need several threads, although they run faster on
them.

## Checking the predictions

The checks of *Assumption checking* ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be
trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model
is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third
judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings
(and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. A model does not keep its
training data, so the checks take them again. A result has R's tables, R's text, which is what it prints, and R's plot.

### Calibration

If the predictive distribution is right, a central interval of *every* level contains the share of the responses that it states, not only the one of
95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0
and 1 (Gneiting, Balabdaoui and Raftery 2007). `checkCalibration` computes the PIT of every row and tests its uniformity. For the cross-validated
model of the automobile data:

```matlab
calibration = checkCalibration(bart_machine_cv, X, 'Seed', 1, 'Plot', false);
disp(calibration)
t = calibration.Table;
check(1839, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1839 -->

The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. `location` is positive if the
responses are higher than predicted, `spread` is positive if the intervals are too narrow and negative if they are too wide, and `omnibus` is the sum
of the three squares. None of them finds anything here: the 50%, 80% and 95% intervals of the held-out rows contain 53.1%, 81.2% and 91.9% of the
prices.

The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise, quantiles or nonparametric
errors, where a test of normal residuals does not apply, and for counts. We use counts to show a model that fails. `bartmachine.bartMachineCount` fits
Poisson and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts drawn by R with `set.seed(1)` (in
`data/counts.csv`), vary more than a Poisson distribution allows:

```matlab
[X_count, y_count] = withoutField(readCsv(fullfile(DATA, 'counts.csv')), 'y');
poisson = bartmachine.bartMachineCount(X_count, y_count, 'Seed', 1, 'NumThreads', 4);
negativeBinomial = bartmachine.bartMachineCount(X_count, y_count, 'Family', 'negative_binomial', 'Seed', 1, 'NumThreads', 4);
calibration = checkCalibration(poisson, X_count, 'Seed', 1);
disp(calibration)
t = calibration.Table;
check(1860, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
checkCalibration(negativeBinomial, X_count, 'Seed', 1);
```
<!-- R: 1860 -->

The large positive `spread` says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has $p = 0.90$, and the 95% intervals contain 94%.

In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The Poisson model's intervals are too narrow at every level.

Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one $\sigma^2$ are when the noise changes with a predictor; the tests of *Constant variance* look for that. In a small simulation in R (60
data sets of 300 rows per model; `calibration/model_diagnostics/` in the repository) the tests rejected right models in 0 to 7% of the data sets at
the 5% level and found overdispersed counts always.

### Simulated against observed responses

A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, `checkPosteriorPredictive` gives:

```matlab
predictive = checkPosteriorPredictive(poisson, X_count, 'Seed', 1, 'Plot', false);
disp(predictive)
t = predictive.Table;
check(1918, 'table', [t.observed, t.mean, t.lower, t.upper, t.p_value, t.num_draws]');
```
<!-- R: 1918 -->

The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
(smallest $p$-value 0.79). `'Statistics'` takes other choices, also a function of yours. By default the simulated responses are in sample, since
out-of-fold ones, which need `'KFolds'` fits, found the same faults about equally often in the simulation.

To choose between models that differ in their noise, `logPredictiveDensity` adds up the logarithms of the densities that the models of the other folds
give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:

```matlab
densities = {logPredictiveDensity(poisson, X_count, 'Seed', 1), logPredictiveDensity(negativeBinomial, X_count, 'Seed', 1)};
for i = 1:2, disp(densities{i}), end
densityRow = @(t) [t.log_density, t.se, t.mean, t.n];
check(1938, 'table', [densityRow(densities{1}.Table), densityRow(densities{2}.Table)]);
```
<!-- R: 1938 -->

The same seed gives both models the same folds, so the two can be compared row by row: `Pointwise` of a result has the log density of every one. The
negative binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling
(Vehtari, Gelman and Gabry 2017), whose weights can be unstable for models as flexible as BART.

### Where the model is wrong

A model can be calibrated on the whole and still predict too low in one part of the data. `checkSystematicErrorRegions` fits a small tree to the
held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
same tree is fitted to the errors with random signs. For the automobile data no region stands out (all $p \geq 0.865$). In the next example, the model
is given only one of three predictors. The response, in `data/error_regions.csv` (500 rows drawn by R with `set.seed(1)`), is $2 x_1$ plus 3 where
$x_2 > 0.8$ and $x_3 > 0.7$, plus standard normal noise:

```matlab
[X_region, y_region] = withoutField(readCsv(fullfile(DATA, 'error_regions.csv')), 'y');
x1Only = struct('x1', X_region.x1);
withoutX2X3 = bartmachine.bartMachine(x1Only, y_region, 'Seed', 1, 'NumThreads', 4);
regions = checkSystematicErrorRegions(withoutX2X3, x1Only, 'SearchIn', X_region, 'Seed', 1, 'Plot', false);
t = regions.Table;
fprintf('%29s %3s %10s %7s\n', 'region', 'n', 'mean_error', 'p_value');
for i = 1:numel(t.n), fprintf('%29s %3d %10.7f %7.3f\n', t.region{i}, t.n(i), t.mean_error(i), t.p_value(i)); end
check(1960, 'table', [t.n, t.mean_error, t.p_value]');
```
<!-- R: 1960 -->

The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. `checkCalibration` finds nothing wrong with
this model (omnibus $p = 0.33$): its $\sigma^2$ takes in what the mean leaves out. `'SearchIn'` is what finds the region, as the errors do not depend
on the model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors that are symmetric
about 0. For others it is approximate: with a right model, the smallest $p$-value was below 0.05 in 13% of the simulated data sets for a binary
response and in 10% for negative binomial counts, so for these take the regions as a hint.

### New rows far from the training data

Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
is an extrapolation. `checkExtrapolation` computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:

```matlab
newCars = rowsOf(X, 1:3);
newCars.horsepower = [100; 200; 600];
newCars.width = [66; 66; 90];
extrapolation = checkExtrapolation(bart_machine_cv, X, newCars, 'Plot', false);
disp(extrapolation)
t = extrapolation.Table;
check(1991, 'table', [t.dissimilarity, t.nearest]');
```
<!-- R: 1991 -->

The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
narrow its interval.

# Understanding a model

This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
depend on them.

## Variable importance

Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's `investigate_var_importance` averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). `bartmachine.investigateVarImportance` builds those models, and `bartmachine.plot`
draws the averages with 95% confidence intervals:

```matlab
modelOptions = {'K', 2, 'Nu', 3, 'Q', 0.99, 'NumChains', 4, 'Seed', 1};   % those of bart_machine_cv, besides its number of trees
importance = bartmachine.investigateVarImportance(X, y, 'NumReplicates', 20, modelOptions{:});
bartmachine.plot(importance);
```

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule (`'Type', 'trees'`, R's `type = "trees"`), a predictor that a tree splits on many
times (to fit a nonlinear effect, say) counts once:

```matlab
vi = bartmachine.investigateVarImportance(X, y, 'Type', 'trees', 'NumReplicates', 5, modelOptions{:});
[shares, order] = sort(vi.Mean, 'descend');   % sort is stable: ties keep the order of the features
for i = 1:5
    fprintf('%-12s %.3f\n', vi.Features{order(i)}, shares(i));
end
check(2053, 'props', shares(1:5)); check(2053, 'names', vi.Features(order(1:5)));
```

<!-- R: 2053 -->

`getVarCountsOverChain` gives the number of splits on each feature in each posterior draw, and `getVarPropsOverChain` their shares.

## Tests

R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
a set of variables or any variable matters (`cov_importance_test`), and whether a linear model would have captured the relationship
(`linearity_test`). (The checks of BART's own assumptions are in *Assumption checking*.)

### Does a variable matter?

Does $x_j$ affect the response, controlling for the other variables? We record the pseudo-$R^2$ of the model, then permute the column of $x_j$, which
destroys any relationship between $x_j$ and $y$, build a model of the permuted data and record its "null" pseudo-$R^2$, and repeat. The $p$ value is
the share of the models, the null ones and the model itself, whose pseudo-$R^2$ is at least as large: if $b$ of $B$ null samples are,
$p = (b + 1) / (B + 1)$, which is never zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a
set of covariates, the rows of their columns are permuted together, which keeps the relations between them; to test all covariates, the response is
permuted instead. The models of the null samples have the settings of the model, including its number of chains.

```matlab
top10 = {'width', 'curb_weight', 'city_mpg', 'length', 'horsepower', 'body_style', 'engine_size', 'highway_mpg', 'peak_rpm', 'wheel_base'};
cvOptions = [modelOptions, {'NumTrees', 200}];
tested = {{'width'}, {'body_style'}, top10, {}};
names = {'width', 'body_style', 'the 10 most split-on', 'all covariates'};
pvals = zeros(1, 4);
tests = cell(1, 4);
for i = 1:4
    if isempty(tested{i})
        tests{i} = bartmachine.covImportanceTest(X, y, cvOptions{:});
    else
        tests{i} = bartmachine.covImportanceTest(X, y, 'Covariates', tested{i}, cvOptions{:});
    end
    pvals(i) = tests{i}.PValue;
    fprintf('%-22s p = %.3f\n', names{i}, pvals(i));
end
check(2163, 'pvals', pvals);
```

<!-- R: 2163 -->

`body_style` is a factor: its indicators are permuted together. Neither `width` ($p = 0.98$) nor `body_style` ($p = 0.53$) has a significant effect at
the 5% level, and the ten most split-on variables together have an effect ($p = 0.03$), but not a strong one, although they clearly matter. Permuting
`width` leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. The other reason is the test statistic, the *in-sample*
pseudo-$R^2$: a model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other
predictors, can even give the trees more ways to fit the training data. A large $p$ value is therefore no proof that a variable is useless. The test
of all covariates is extremely significant ($p < 0.01$), as it should be. The plots show the null samples and, as a blue line, the model:

```matlab
for i = 1:4
    bartmachine.plot(tests{i}, 'Title', names{i});
end
```

R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more (the sequential $p$ value of Besag and Clifford
1991); without an effect this saves most of the time. So can `bartmachine.covImportanceTest` with `'StopAlpha'`. The tests above build all the null
models, as R's vignette does.

### Is a linear model enough?

The toolbox can also check an assumption of the *linear* model: that the response is a linear function of the predictors. R's `linearity_test`,
`bartmachine.linearityTest` here, fits a linear model, builds a model of its residuals and compares its fit with that of models of null draws of the
residuals, as the test of all covariates (see *Does a variable matter?*) does. The null draws are not permutations but sign flips: each residual keeps
its record and its size, divided by $\sqrt{1 - h_i}$ with $h_i$ its leverage, and gets a random sign, and the regression on the design is taken once
more. If the noise is independent and symmetric about 0, a random sign does not change its distribution, whatever its variance, so the test keeps its
level when the noise has unequal variances, which permuting the residuals does not (the wild bootstrap, Wu 1986, Mammen 1993; a sign-flip test,
Hemerik, Goeman and Finos 2020). The scaling gives each record the variance of its noise again (Davidson and Flachaire 2008), and the second
regression makes the draws orthogonal to the design, as the residuals are (Freedman and Lane 1983); without it the null models fitted the linear trend
that the draws had, and the test was conservative.

```matlab
linearity = bartmachine.linearityTest(X, y, 'NumPermutations', 100, 'Seed', 1, 'NumChains', 4);
fprintf('p value: %.8f\n', linearity.PValue);
check(2239, 'pval', linearity.PValue);
```

<!-- R: 2239 -->

None of the 100 models of null draws predicted them as well as the model of the actual residuals ($p = 1/101$, the smallest $p$ value possible with
100 draws): a linear model misses part of the relationship.

## Partial dependence

How does $x_j$ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

$$f_j(x_j) = \mathbb{E}_{\mathbf{x}_{-j}}\left[f(x_j, \mathbf{x}_{-j})\right]$$

is estimated by $\hat{f}_j(x_j) = \frac{1}{n} \sum_{i=1}^n \hat{f}(x_j, \mathbf{x}_{-j,i})$, the average prediction over the training data with $x_j$
set to a value. As BART has a posterior distribution, each draw gives such an average, and their quantiles are credible bands. R's `pd_plot` evaluates
it at the 5th, 10th, 20th, ..., 90th and 95th percentiles of the predictor, which `quantile7` computes as R's `quantile` does:

```matlab
levels = [0.05 0.1 0.2 0.3 0.4 0.5 0.6 0.7 0.8 0.9 0.95];
pdPlot(bart_machine_cv, X, 'horsepower', unique(quantile7(X.horsepower, levels)));
pdPlot(bart_machine_cv, X, 'stroke', unique(quantile7(X.stroke, levels)));
% the means over the draws, as R's: by the engine, which adds in R's order
pd = pdPlot(bart_machine_cv, X, 'horsepower', quantile7(X.horsepower, [0.05 0.95]), 'Plot', false);
prices = exp(bartmachine.internal.reduce(pd.Averages, 2, true))';
fprintf('price at the 5%% and 95%% quantiles of horsepower: %.0f and %.0f\n', round(prices / 10) * 10);
check(2296, 'prices', prices);
```

<!-- R: 2296 -->

Over most of the range of `horsepower`, the price is predicted to increase by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. `stroke` seemed relatively unimportant, and its partial dependence is small,
yet nonlinear. `pdPlot` also returns the average for every posterior draw (`Averages`, values $\times$ draws), for custom plots; R's `prop_data`, a
random share of the rows, is a subset of the rows here.

## Drawing the trees

The sections above summarize a model over all its trees. The trees themselves can be drawn: with `PrintTreeIllustrations`, a fit draws, after the
model is built, the trees of every posterior sample side by side into a PNG file in the working directory: `BART_sample_00001.png`,
`BART_sample_00002.png`, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
and four posterior samples:

```matlab
bartmachine.bartMachine(X, y, 'NumTrees', 3, 'NumSamples', 4, 'NumChains', 1, 'Seed', 10, 'PrintTreeIllustrations', true);
pictures = dir('BART_sample_*.png');
disp({pictures.name}');
[picture, colors] = imread('BART_sample_00001.png');
figure(); image(picture); colormap(colors); axis image off
delete('BART_sample_*.png');
```

A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches
a leaf (blue). A nominal predictor is split through the indicators of its levels, so `wheel_drive_fwd <= 0` sends the cars without front-wheel drive
to the left. For regression, the value of a leaf is on the scale of the response (here the logarithm of the price), as if its tree were the whole
model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice ($m - 1$
times) the middle of the range of $y$, around which every tree is centered. For classification the values are those of the trees on the probit scale.
For a model that handles missing values, the picture does not show the side to which a split sends them; `extractRawNodeData` returns it, with
everything else about the nodes.

The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts,
censoring, heteroskedastic noise), whose picture has the trees of $f$ only, and for the model that the cross-validated fit finally builds. Models of
more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles) refuse it.

# Missing data and variable selection

This section fits models to data with missing values and selects the predictors that matter (the methods are in *Missing data in bartMachine* and
*Variable selection by permutation* above).

## Incorporating missing data

bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): with
`'UseMissingData', true`, a splitting rule sends the rows with a missing value to the left or to the right, or splits on whether the value is missing.
With `'MissingIndicators', true`, indicators of the missing values are added to the predictors. A model of all 201 automobiles:

```matlab
automobileAll = readCsv(fullfile(DATA, 'automobile.csv'));
[X, y] = withoutField(automobileAll, 'log_price');
bart_machine = bartmachine.bartMachine(X, y, 'UseMissingData', true, 'MissingIndicators', true, 'Seed', 1, 'NumThreads', 4);
showSummary(bart_machine, 2419);
```

<!-- R: 2419 -->

The model has the 41 rows with missing values, and $p$ rose from 41 to 50. (For the least-squares estimate of $\sigma^2$ in the summary, a missing
value is replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

```matlab
[Xc, yc] = withoutField(completeRows(automobileAll), 'log_price');
completeModel = bartmachine.bartMachine(Xc, yc, 'NumSamples', 10, 'NumBurnIn', 10, 'Seed', 1);
completeFeatures = completeModel.Features;
newFeatures = bart_machine.Features(~ismember(bart_machine.Features, completeFeatures));
disp(newFeatures)
check(2453, 'names', newFeatures);
```

<!-- R: 2453 -->

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

```matlab
bart_machine = bartmachine.bartMachine(X, y, 'UseMissingData', true, 'Seed', 1, 'NumChains', 4);
x_star = rowsOf(X, 20);
before = calcCredibleIntervals(bart_machine, x_star);
x_star.curb_weight = NaN;
x_star.symboling = NaN;
after = calcCredibleIntervals(bart_machine, x_star);
fprintf('%.2f %.2f\n', before, after);
check(2486, 'ci', before); check(2494, 'ci', after);
```

<!-- R: 2486 2494 -->

To impute missing values instead, do so before fitting.

## Selecting variables

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the $1 - \alpha$ quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the null
proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. The models on permuted responses have one chain, as in R:

```matlab
vs = bartmachine.varSelectionByPermute(X, y, 'Model', {'UseMissingData', true, 'Seed', 1, 'NumChains', 1});
rules = {'Local', 'GlobalMax', 'GlobalSe'};
ruleLines = [2524 2534 2540];
for r = 1:3
    chosen = vs.(rules{r});
    [~, which] = ismember(chosen, vs.Features);
    [~, order] = sort(-vs.InclusionProportions(which));   % by their share, largest first
    chosen = chosen(order);
    fprintf('%-10s %s\n', rules{r}, strjoin(chosen, ' '));
    check(ruleLines(r), 'names', chosen);
end
```

<!-- R: 2524 2534 2540 -->

The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules:

```matlab
bartmachine.plot(vs, 'NumVarPlot', 30);
```

In the top panel, a predictor is selected by the local rule (a solid dot) if its inclusion proportion exceeds the green line, a threshold from its own
permutation distribution, and not (an open dot) otherwise. In the bottom panel, the red line is the cutoff of the global max rule and the blue lines
those of the global SE rule: a solid dot passes the first, an asterisk only the second, and an open dot neither.

How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
(`calibration/inference/var_selection_study.R`, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to $\alpha$ in every setting. This is a property of the rules, not of their
implementation (the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection,
which costs power for weak effects, so the local rule is the one to use when weak effects matter.

Which rule is best depends on how sparse the problem is, which is usually unknown. R's `var_selection_by_permute_cv` chooses the rule by
cross-validation, and here it chooses the local rule. The toolbox has it as `bartmachine.varSelectionByPermuteCv`, with R's results; it repeats the
selection in every fold, so this page does not run it.

# Priors and interactions

This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.

## Informed prior information on covariates

Prior information about the predictors can be given as weights (`'CovPriorVec'`), which the engine normalizes into probabilities: covariates believed
to matter are then proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,

$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{7}$$

with 5 predictors that matter and 95 that do not, and $\sigma = 1$: 500 observations for training and 500 for testing (drawn by R with
`set.seed(11)`). We give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

```matlab
p = 5; p0 = 95;
prior = [10 * ones(1, p), ones(1, p0)];
[X, y] = withoutField(readCsv(fullfile(DATA, 'friedman_informed_train.csv')), 'y');
[Xtest, ytest] = withoutField(readCsv(fullfile(DATA, 'friedman_informed_test.csv')), 'y');
rmseOf = @(model, X, y) getfield(bartmachine.regressionErrors(y, predict(model, X)), 'rmse');   % by the engine, as R's

bart_machine = bartmachine.bartMachine(X, y, 'Sparse', false, 'Seed', 1, 'NumChains', 4);
bart_machine_informed = bartmachine.bartMachine(X, y, 'CovPriorVec', prior, 'Sparse', false, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n%.6f\n', rmseOf(bart_machine, Xtest, ytest), rmseOf(bart_machine_informed, Xtest, ytest));
check(2680, 'rmse', rmseOf(bart_machine, Xtest, ytest)); check(2689, 'rmse', rmseOf(bart_machine_informed, Xtest, ytest));
```

<!-- R: 2680 2689 -->

Both models turn off the sparse prior (`'Sparse', false`), which is on by default since bartMachine 2.3.0, so that the weights are the only prior
information. A correctly informed prior improves the predictions substantially. Which predictors matter is often unknown; with `'Sparse', true` the
weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on;
weights given as above are then their prior means:

```matlab
bart_machine_sparse = bartmachine.bartMachine(X, y, 'Sparse', true, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n', rmseOf(bart_machine_sparse, Xtest, ytest));
check(2707, 'rmse', rmseOf(bart_machine_sparse, Xtest, ytest));
```

<!-- R: 2707 -->

In R the posterior means of the weights (`bart_machine_sparse$fit$split_probs`) single out the five predictors that matter: 0.284, 0.253, 0.158, 0.142
and 0.089 for $x_1$, $x_2$, $x_4$, $x_3$ and $x_5$, and at most 0.007 for the others; the toolbox does not return them. Their inclusion proportions
tell the same story:

```matlab
shares = getVarPropsOverChain(bart_machine_sparse);
[shares, order] = sort(shares, 'descend');
for i = 1:7
    fprintf('%-4s %.3f\n', bart_machine_sparse.Features{order(i)}, shares(i));
end
```

By default the weights of the indicators of a factor's levels are divided by the number of levels, so that a factor has the weight of a numeric
column. With `'FactorOrders', 30`, every factor with more than two levels is represented by 30 numeric predictors instead, each with the levels in a
random order, so that a split separates two random sets of levels, as in flexBART (Deshpande 2025).

## Interaction effect detection

Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on $x_j$ we count the rules on
$x_k$ below it, adding the counts of $(j, k)$ and $(k, j)$. Summed over the trees and the posterior draws, and averaged over 25 models (of 20 trees,
by `bartmachine.interactionInvestigator`, R's `interaction_investigator`), they show which interactions the model uses. On the Friedman function with
10 covariates (500 observations, drawn by R with `set.seed(12)`):

```matlab
[X, y] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumChains', 4);
pairs = bartmachine.interactionInvestigator(X, y, 'NumReplicates', 25, 'Seed', 1, 'NumChains', 4);
bartmachine.plot(pairs, 'NumVarPlot', 10);
```

The interaction between $x_1$ and $x_2$ is by far the most important one: the model finds the single true interaction, $\sin(\pi x_1 x_2)$. The
segments atop the bars are 95% confidence intervals; `pairs.Mean` and `pairs.Sd` have the numbers. Which of these interactions are *significant* is
not addressed here.

## Interaction constraints

`'InteractionConstraints'` restricts which predictors may interact: a cell array of groups of columns (names, or numbers from 1). Below splits on
predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A
group of one predictor makes its effect additive. In the Friedman function only $x_1$ and $x_2$ interact, so we allow that interaction alone, and
compare with the default model on 1,000 test observations:

```matlab
[Xtest, ytest] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_test.csv')), 'y');
bart_machine_constrained = bartmachine.bartMachine(X, y, 'InteractionConstraints', {{'X1', 'X2'}, {'X3'}, {'X4'}, {'X5'}}, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n%.6f\n', rmseOf(bart_machine, Xtest, ytest), rmseOf(bart_machine_constrained, Xtest, ytest));
check(2829, 'rmse', rmseOf(bart_machine, Xtest, ytest)); check(2840, 'rmse', rmseOf(bart_machine_constrained, Xtest, ytest));
```

<!-- R: 2829 2840 -->

The noise predictors $x_6, \ldots, x_{10}$ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed
prior does.

## Split values from a grid

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With `'NumCuts'` it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

```matlab
[Xh, yh] = withoutField(readCsv(fullfile(DATA, 'heavy_tailed_train.csv')), 'y');
[Xh_test, yh_test] = withoutField(readCsv(fullfile(DATA, 'heavy_tailed_test.csv')), 'y');
bart_machine_default = bartmachine.bartMachine(Xh, yh, 'Seed', 2, 'NumChains', 4);
bart_machine_grid = bartmachine.bartMachine(Xh, yh, 'NumCuts', 100, 'Seed', 2, 'NumChains', 4);
fprintf('%.5f\n%.5f\n', rmseOf(bart_machine_default, Xh_test, yh_test), rmseOf(bart_machine_grid, Xh_test, yh_test));
check(2866, 'rmse', rmseOf(bart_machine_default, Xh_test, yh_test)); check(2882, 'rmse', rmseOf(bart_machine_grid, Xh_test, yh_test));
```

<!-- R: 2866 2882 -->

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
3% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

# Extensions of the model

This section extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses, noise whose variance
depends on the predictors, a transformed response, quantiles, errors of any shape and counts; and several models can be averaged.

## A linear part and random intercepts

The model can have a linear part and random intercepts beside the sum of trees, as stan4bart (Dorie et al. 2022) does with Stan:
$Y = X_{\text{lin}}\beta + b_g + f(\mathbf{x}) + \varepsilon$, with $\beta \sim N(0, \mathbf{I})$ on standardized covariates, $b_g \sim N(0, \tau^2)$
and a half-Cauchy prior on $\tau$. This prior is new in version 2.4.0. The inverse gamma prior of $\tau^2$ that version 2.3.0 had kept $\tau^2$ too
large: in simulations with 20 groups its 95% interval held the true value in about 78% of the data sets, now in 92 to 97%. With many small groups that
differ little $\tau^2$ mixes slowly, so look at its effective sample size (`bartMachineConvergenceDiagnostics` reports it) before you use its
interval.

Each iteration adds conjugate Gibbs steps after the trees, so no Stan is needed. The columns named in `'LinearCovariates'` and `'RandomIntercepts'`
are then not predictors of the trees, which keeps $\beta$ identified. Predictions, credible and prediction intervals include both parts; a group that
is not in the training data gets the intercept 0, and its prediction interval the extra variance $\tau^2$. Here `x1` is linear and `g` has eight
groups (300 rows drawn by R with `set.seed(1)`; `getLinearPart` gives the draws of both parts):

```matlab
[X_clinics, y_clinics] = withoutField(readCsv(fullfile(DATA, 'random_intercepts.csv')), 'y');
mixed = bartmachine.bartMachineExtended(X_clinics, y_clinics, 'LinearCovariates', {'x1'}, 'RandomIntercepts', 'g', 'Seed', 1, 'NumChains', 1);
linearPart = getLinearPart(mixed);
slope = quantile7(linearPart.beta, [0.025 0.5 0.975]);
fprintf('%.6f ', slope); fprintf('\n');
check(2919, 'beta', slope);
```
<!-- R: 2919 -->

```matlab
groups = readCsv(fullfile(DATA, 'random_intercepts_groups.csv'));
withTruth = corrcoef(groups.intercept, mean(linearPart.random_intercepts, 1)');
fprintf('%.3f\n', withTruth(1, 2));
check(2936, 'correlation', withTruth(1, 2));
```
<!-- R: 2936 -->

The true slope is 3, and the second number is the correlation of the estimated with the true intercepts. The same works for classification, where the
linear part is on the probit scale and the latent variables of the probit model carry it.

## Censored responses

For an accelerated failure time model, give the logarithms of the survival or censoring times as the response and the right-censored rows in
`'Censored'`; `'YUpper'` instead gives interval censoring. In every iteration the sampler draws each censored response from its normal distribution
truncated to the interval in which it is known to lie, before the trees are updated, as classification draws its latent variables. Predictions are of
the uncensored response. Ignoring the censoring biases the fit downward (35% of the 400 rows here are censored; the true values are 1.2, 2.0 and 2.8):

```matlab
timesData = readCsv(fullfile(DATA, 'censored.csv'));
X_times = rmfield(timesData, {'y', 'censored'});
aft = bartmachine.bartMachineExtended(X_times, timesData.y, 'Censored', timesData.censored == 1, 'Seed', 2, 'NumChains', 1);
naive = bartmachine.bartMachine(X_times, timesData.y, 'Seed', 2, 'NumChains', 1);
threeRows = struct('x1', [0.1; 0.5; 0.9], 'x2', [0.5; 0.5; 0.5]);
ofAft = predict(aft, threeRows);
ofNaive = predict(naive, threeRows);
fprintf('aft   %.2f %.2f %.2f\n', ofAft.mean);
fprintf('naive %.2f %.2f %.2f\n', ofNaive);
check(2959, 'table', [ofAft.mean(:); ofNaive(:)]);
```
<!-- R: 2959 -->

`bartMachineAftSurvival` gives the survival curves of such a model with the summaries of *Survival times*. In every posterior draw the log-time is
normal with the draw's mean $f(\mathbf{x})$ and standard deviation $\sigma$, so $S(t \mid \mathbf{x})$ is the mean over the draws of
$1 - \Phi((\log t - f(\mathbf{x}))/\sigma)$, the median survival time of a draw is $\exp(f(\mathbf{x}))$, and the restricted mean survival time is the
area under $S$ (computed by the trapezoid rule on the given times). The probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:

```matlab
aftCurves = bartMachineAftSurvival(aft, threeRows, [5 10 20 40]);
fprintf('%.3f %.3f %.3f %.3f\n', aftCurves.survival_mean);   % times x rows: a line per row
check(2991, 'survival', aftCurves.survival_mean);
```
<!-- R: 2991 -->

and the median survival times with their intervals:

```matlab
medians = [aftCurves.median_estimate(:), aftCurves.median_lower(:), aftCurves.median_upper(:)]';
fprintf('%9.6f %9.6f %9.6f\n', medians);
check(3001, 'median', medians);
```
<!-- R: 3001 -->

The true median survival times are $\exp(1.2) = 3.3$, $\exp(2) = 7.4$ and $\exp(2.8) = 16.4$.

For survival times, *Survival times* below models the hazard in discrete time instead.

## Heteroskedastic BART

With `'Heteroskedastic', true` the noise variance depends on $\mathbf{x}$: $s^2(\mathbf{x})$ is the prior estimate of $\sigma^2$ times the product of
the leaf values of a second forest of `'NumVarianceTrees'` trees (50) with inverse gamma leaves (Pratola et al. 2020), whose prior is that of the
variance forest of stochtree. The mean forest's leaf updates and Metropolis-Hastings ratios then weight each row by $1/s^2(\mathbf{x})$, and the
variance forest is updated in the same iteration from the squared residuals, on the logarithmic scale. `'VariancePriorSd'` sets how much the noise may
vary a priori. Prediction intervals use the $s^2(\mathbf{x})$ of each row, and `bartMachineGetSdPosterior` gives the posterior of $s(\mathbf{x})$. The
mean of its draws at three new rows:

```matlab
[X_noisy, y_noisy] = withoutField(readCsv(fullfile(DATA, 'heteroskedastic.csv')), 'y');
noisyModel = bartmachine.bartMachineExtended(X_noisy, y_noisy, 'Heteroskedastic', true, 'Seed', 4, 'NumChains', 1);
noisyRows = struct('x1', [0.5; 0.5; 0.5], 'x2', [0.1; 0.5; 0.9]);
sdHat = mean(bartMachineGetSdPosterior(noisyModel, noisyRows), 2);
fprintf('%.2f ', sdHat); fprintf('\n');
check(3031, 'sd', sdHat);
```
<!-- R: 3031 -->

and the prediction intervals there:

```matlab
ofNoisy = predict(noisyModel, noisyRows);
noisyIntervals = [ofNoisy.prediction_lower(:), ofNoisy.prediction_upper(:)]';
fprintf('%.2f %.2f\n', noisyIntervals);
check(3044, 'pi', noisyIntervals);
```
<!-- R: 3044 -->

The true standard deviations are 0.2, 0.6 and 1.0.

When the noise grows with a predictor, a model with one $\sigma^2$ is wrong in two ways. Its prediction intervals have one width everywhere, too wide
where the noise is small and too narrow where it is large; and the noisiest rows pull its estimate of the mean as hard as the quietest ones. Here the
mean is linear, $5x_1 + 3x_2$, and the standard deviation is $0.05 + 2.5x_1^2$, growing with $x_1$; $x_3$ is noise:

```matlab
growing = readCsv(fullfile(DATA, 'growing_noise_train.csv'));
growingTest = readCsv(fullfile(DATA, 'growing_noise_test.csv'));
X_growing = rmfield(growing, {'y', 'y_flat', 'y_mult'});
X_growingTest = rmfield(growingTest, 'y');
plain = bartmachine.bartMachine(X_growing, growing.y, 'Seed', 6, 'NumChains', 1);
het = bartmachine.bartMachineExtended(X_growing, growing.y, 'Heteroskedastic', true, 'Seed', 6, 'NumChains', 1);
```

The residual plot of the model with one $\sigma^2$ shows the problem at once: the residuals fan out as the fitted values grow, which they would not if
the noise had one variance.

```matlab
checkAssumptionHomoskedasticity(plain, X_growing, 'Tests', {'white'});
```

The spread of the residuals grows with the fitted values, the sign that `'Heteroskedastic', true` is needed. On new data, the heteroskedastic model
estimates the mean better, since it weights each row by $1/s^2(\mathbf{x})$ (the error is that of the posterior mean against the true mean, which a
simulation knows):

```matlab
errorOfMean = @(yHat) sqrt(mean((5 * growingTest.x1 + 3 * growingTest.x2 - yHat(:)) .^ 2));
hetTest = predict(het, X_growingTest);
meanErrors = [errorOfMean(predict(plain, X_growingTest)), errorOfMean(hetTest.mean)];
fprintf('plain %.3f, heteroskedastic %.3f\n', meanErrors);
check(3106, 'errors', meanErrors);
```
<!-- R: 3106 -->

and its 95% prediction intervals hold near 95% of new responses wherever they are, while those of the model with one $\sigma^2$ hold all of them where
the noise is low and 0.711 where it is high (the three groups of new rows have the lowest, the middle and the highest third of the standard
deviations):

```matlab
noise = 0.05 + 2.5 * growingTest.x1 .^ 2;
cuts = quantile7(noise, [1/3 2/3]);
third = 1 + (noise > cuts(1)) + (noise > cuts(2));   % 1 low, 2 middle, 3 high noise
plainEnds = calcPredictionIntervals(plain, X_growingTest);
insidePlain = plainEnds(:, 1) <= growingTest.y & growingTest.y <= plainEnds(:, 2);
insideHet = hetTest.prediction_lower(:) <= growingTest.y & growingTest.y <= hetTest.prediction_upper(:);
coverages = [accumarray(third, insidePlain, [3 1], @mean), accumarray(third, insideHet, [3 1], @mean)];
fprintf('                  low middle  high\nplain           %5.3f  %5.3f %5.3f\nheteroskedastic %5.3f  %5.3f %5.3f\n', coverages);
check(3121, 'coverage', coverages);
```
<!-- R: 3121 -->

**The tests on these data.** The three tests of `checkAssumptionHomoskedasticity` are described, with their error rates, in *Constant variance*. On
the data of the example, all three reject constant variance, the BART test with the smallest $p$-value that 50 permutations allow:

```matlab
fanTests = checkAssumptionHomoskedasticity(plain, X_growing, 'Seed', 6, 'Plot', false);
t = fanTests.Table;
disp(t);
check(3144, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 3144 -->

and with the same predictors and constant noise none does:

```matlab
plainFlat = bartmachine.bartMachine(X_growing, growing.y_flat, 'Seed', 6, 'NumChains', 1);
flatTests = checkAssumptionHomoskedasticity(plainFlat, X_growing, 'Seed', 6, 'Plot', false);
t = flatTests.Table;
disp(t);
check(3158, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 3158 -->

## Transforming the response

For a positive, right-skewed response whose spread grows with its mean there is a second remedy besides the variance forest: a model of $\log y$. If
the effects and the noise are multiplicative, $y = \exp(f(\mathbf{x}) + \varepsilon)$ with $\varepsilon \sim N(0, \sigma^2)$, the logarithm makes the
noise constant and often the mean simpler, which the variance forest cannot do. With `'ResponseTransform', 'log'` the model is fitted to $\log y$ and
predicts on the scale of $y$:

```matlab
logFit = bartmachine.bartMachineExtended(X_growing, growing.y_mult, 'ResponseTransform', 'log', 'Seed', 8, 'NumChains', 1);
ofLogFit = predict(logFit, X_growingTest);   % mean, and the ends prediction_lower and prediction_upper
```

`predict` gives the conditional mean of $y$, which is $\exp(f(\mathbf{x}) + \sigma^2 / 2)$, averaged over the posterior draws; the exponential of a
prediction of $\log y$ would only estimate the conditional median. `bartmachine.kFoldCv` takes the same option, and its errors are on the scale of $y$
too.

Two simulations compare the three models. Where the effects are multiplicative ($y = \exp(0.7u(\mathbf{x}) + \varepsilon)$), the model of $\log y$ had
the smallest error in all 20 data sets: an RMSE of the mean of 0.308, against 0.538 of the heteroskedastic model and 0.561 of that with one
$\sigma^2$. Where the mean is additive on the scale of $y$, it had a larger error than the heteroskedastic model in all 20: 1.582, against 1.156, and
1.248 with one $\sigma^2$. The 90% prediction intervals of all three covered 89 to 90% of new responses. These are means over 20 data sets with 1,000
rows and 1,000 test rows, default settings and one chain, run in R on the same engine.

The tests of constant variance cannot tell the two cases apart: Breusch-Pagan and White rejected for the model with one $\sigma^2$ in all 40 data
sets. Therefore try `'Heteroskedastic', true` first, since it keeps the scale of $y$; for a positive, right-skewed response fit the model of $\log y$
too, and keep the one that predicts better out of sample, with both errors on the scale of $y$. For a response with zeros, *Responses with many zeros*
has a model of its own. With a model of $\log y$, variable importance, interactions and covariate tests are about $\log y$.

## Quantiles, errors of any shape and counts

The models so far describe the mean of a continuous response with normal noise. Three options, in MATLAB since version 2.4.0, replace this part of the
model and keep the trees.

### Quantiles

With `'Quantile', p` the trees model the $p$ quantile of the response instead of its mean (Kindo et al. 2016). The errors then have an asymmetric
Laplace distribution whose $p$ quantile is 0, which makes the fit minimize the check loss of quantile regression, and which is a mixture of normals
(Kozumi and Kobayashi 2011), so that the trees are updated as usual. Here the noise is skewed and its spread grows with `x1`:
$y = 4x_1 + (0.5 + x_1)E$ with $E$ exponential (500 rows drawn by R with `set.seed(11)`). The 0.05 and the 0.95 quantile at three new rows, each
beside the true one:

```matlab
skewed = readCsv(fullfile(DATA, 'skewed_train.csv'));
fresh = readCsv(fullfile(DATA, 'skewed_test.csv'));
X_skew = rmfield(skewed, {'y_skew', 'y_exp'});
X_fresh = rmfield(fresh, {'y_skew', 'y_exp'});
meanOf = @(model, rows) getfield(predict(model, rows), 'mean');
q05 = bartmachine.bartMachineExtended(X_skew, skewed.y_skew, 'Quantile', 0.05, 'Seed', 11, 'NumChains', 1);
q95 = bartmachine.bartMachineExtended(X_skew, skewed.y_skew, 'Quantile', 0.95, 'Seed', 11, 'NumChains', 1);
truth = @(p) 4 * threeRows.x1 - (0.5 + threeRows.x1) * log(1 - p);
quantiles = [meanOf(q05, threeRows), truth(0.05), meanOf(q95, threeRows), truth(0.95)]';
fprintf('   q05 true_q05    q95 true_q95\n');
fprintf('%6.2f %8.2f %6.2f %8.2f\n', quantiles);
check(3236, 'table', quantiles);
```
<!-- R: 3236 -->

The two predictions are the ends of a 90% interval for a new response. We check it on 5,000 new rows, by the shares of the responses below the lower
and above the upper one:

```matlab
beyond = [mean(fresh.y_skew < meanOf(q05, X_fresh)), mean(fresh.y_skew > meanOf(q95, X_fresh))];
fprintf('below %.3f, above %.3f\n', beyond);
check(3260, 'beyond', beyond);
```
<!-- R: 3260 -->

About 7.5% of the responses are beyond each end instead of 5%, so the interval contains 85% of them, not 90%. With 500 rows, two quantiles this far
out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond it, here the upper one, is
uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a device and not a model of
the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise (`calibration/quantile_bart/` in the repository) the 95% intervals of
the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so their predictions can cross.
`bartmachine.kFoldCv` reports the check loss, by which settings can be compared; the default of $k$ is 5 for these models.

### Errors of any shape

If the shape of the noise is unknown but the same for all rows, `'NonparametricErrors', true` estimates it along with the trees, as a
Dirichlet-process mixture of normals (George et al. 2019). The noise may then be skewed, heavy-tailed or have several modes. `getErrorDensity` gives
the estimated density, for errors whose mean is 0. In this example the errors are exponential; the table has the true density at five errors, its
estimate and a 95% credible interval:

```matlab
anyShape = bartmachine.bartMachineExtended(X_skew, skewed.y_exp, 'NonparametricErrors', true, 'Seed', 12, 'NumChains', 1);
errorsAt = [-1.5; -0.75; 0; 1; 3];
density = getErrorDensity(anyShape, 'Grid', errorsAt);
shape = [errorsAt, (errorsAt >= -1) .* exp(-(errorsAt + 1)), density.density(:), density.intervals]';
fprintf(' error truth estimate ci_lower ci_upper\n');
fprintf('%6.2f %5.3f %8.3f %8.3f %8.3f\n', shape);
check(3286, 'table', shape);
```
<!-- R: 3286 -->

We compare the prediction intervals with those of a model with normal errors, on 5,000 new rows: the shares of the responses below and above the
intervals:

```matlab
normalErrors = bartmachine.bartMachine(X_skew, skewed.y_exp, 'Seed', 12, 'NumChains', 1);
ofShape = predict(anyShape, X_fresh);
normalEnds = calcPredictionIntervals(normalErrors, X_fresh);
misses = [mean(fresh.y_exp < ofShape.prediction_lower(:)), mean(fresh.y_exp > ofShape.prediction_upper(:)), ...
          mean(fresh.y_exp < normalEnds(:, 1)), mean(fresh.y_exp > normalEnds(:, 2))];
fprintf('           below above\nany shape  %.3f %.3f\nnormal     %.3f %.3f\n', misses);
check(3304, 'misses', misses);
```
<!-- R: 3304 -->

The estimate follows the skewed density, smoothed where the true one jumps from 0 to its peak at $-1$. The 95% prediction intervals of both models
contain about 95 to 97% of new responses, but those of the model with normal errors miss on one side only: they reach down to values that never occur
and are too short above. Prediction intervals are the quantiles of the mixture. If the noise also changes with the predictors, use `'Quantile', p` or
`'Heteroskedastic', true` instead: the options cannot be combined.

### Counts

`bartmachine.bartMachineCount` fits counts with log-linear trees (Murray 2021): the logarithm of the rate is a sum of trees. The counts are Poisson,
or with `'Family', 'negative_binomial'` vary more, with variance $\mu + \mu^2 / \kappa$ for the mean $\mu$ and a $\kappa$ drawn with the trees. If the
counts were made over different times or populations, give these as `'Exposure'`. Here 500 counts of visits over 1 to 5 hours have the rate
$\exp(1 + x_1)$ per hour and $\kappa = 2$; the predictions are for 1, 1 and 4 hours:

```matlab
visits = readCsv(fullfile(DATA, 'visits.csv'));
visitModel = bartmachine.bartMachineCount(rmfield(visits, {'hours', 'visits'}), visits.visits, 'Family', 'negative_binomial', 'Exposure', visits.hours, ...
                                          'Seed', 13, 'NumChains', 1);
expected = predict(visitModel, threeRows, 'Exposure', [1; 1; 4]);
counts = [[1; 1; 4] .* exp(1 + threeRows.x1), expected.mean(:), expected.lower(:), expected.upper(:), expected.pi_lower(:), expected.pi_upper(:), ...
          expected.prob_zero(:)]';
fprintf(' truth  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero\n');
fprintf('%6.2f %6.2f %8.2f %8.2f %8d %8d %9.2f\n', counts);
check(3333, 'table', counts);
```
<!-- R: 3333 -->

```matlab
kappa = quantile7(getfield(summaryValues(visitModel), 'dispersion'), [0.025 0.5 0.975]);
fprintf('%.2f ', kappa); fprintf('\n');
check(3349, 'kappa', kappa);
```
<!-- R: 3349 -->

`y_hat` is the expected count at the given exposure, with its credible interval; `pi_lower` and `pi_upper` are the ends of the prediction interval of
a new count, and `prob_zero` is the probability of a zero. The last line has the 0.025, 0.5 and 0.975 quantiles of the draws of $\kappa$.
*Calibration* above shows how to find out whether a Poisson model is enough. The same log-linear trees are a method for more than two classes too
(`logit`, in *More than two classes*).

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. `bartmachine.bartMachineArr` builds all 10 from the data and the
options, the first being the model of `bartmachine.bartMachine`, and `bartmachine.predictBartMachineArr` averages the predictions as R does. On the
Friedman data with 10 covariates and the 1,000 test observations of *Interaction constraints*:

```matlab
[Xarr, yarr] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
[Xarr_test, yarr_test] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_test.csv')), 'y');
bart_machine_arr = bartmachine.bartMachineArr(Xarr, yarr, 10, 'Seed', 1, 'NumChains', 4);   % R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = bartmachine.predictBartMachineArr(bart_machine_arr, Xarr_test);
rmseArr = sqrt(mean((y_hat_arr - yarr_test) .^ 2));
fprintf('%.6f\n', rmseArr);
check(3376, 'rmse', rmseArr);
```

<!-- R: 3376 -->

The RMSE is lower than the 1.218 of the single model, at ten times the cost.

# Saving and reproducing

This section saves a model and reads it back, also in another language, and gets the same results again.

## Model persistence across sessions and languages

A model is written to a file (`bartMachineSave(model, path)`), or turned into bytes (`toBytes`, read back by `bartmachine.fromBytes`), in the engine's
own format, which the packages for every language read alike: R reads it with `bart_machine_load()`, and a model built here predicts the same in R,
Python or Julia. For the same data, options and seed every language writes the same bytes. The training data are not in the file, nor the labels of
the two classes of a classification model (give them to `bartmachine.bartMachineLoad`). In MATLAB a model can also be stored in a MAT-file with the
built-in `save`, which keeps the labels of the classes.

```matlab
bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumChains', 4);   % R's bartMachine(X, y, seed = 1), on the Friedman data above
modelFile = [tempname() '.bart'];
bartMachineSave(bart_machine, modelFile);                          % R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = bartmachine.bartMachineLoad(modelFile);                              % R's bart_machine_load, in this or any other language
yHat = predict(loaded, rowsOf(X, 1:4));
fileInfo = dir(modelFile);
sameBits = isequal(yHat, predict(bart_machine, rowsOf(X, 1:4)));
fprintf('%.6f ', yHat); fprintf('\n%.5f %d\n', fileInfo.bytes / 1e6, sameBits);
check(3414, 'y_hat', yHat'); check(3491, 'size', fileInfo.bytes / 1e6); check(3491, 'same', double(sameBits));
```

<!-- R: 3414 3491 -->

The training data are the Friedman data above ($n = 500$, $p = 10$); the file is that of R, byte for byte, and its size is R's. A loaded model
predicts and gives intervals, and has its draws of $\sigma^2$ and its trees; what it does not have is the record of its sampler (the burn-in and the
acceptance of the proposals), which `plotConvergenceDiagnostics` needs. The functions that build many models (`bartmachine.kFoldCv`,
`bartmachine.covImportanceTest` and the others) take the data and the options, not a model.

## Reproducibility

The `'Seed'` makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
from the seed, so that with `'NumChains'` a seeded model is the same for any number of threads, and on every platform:

```matlab
bm4 = bartmachine.bartMachine(X, y, 'NumChains', 4, 'Seed', 1, 'NumThreads', 4);
bm1 = bartmachine.bartMachine(X, y, 'NumChains', 4, 'Seed', 1, 'NumThreads', 1);
same = isequal(predict(bm4, X), predict(bm1, X));
disp(same)
check(3575, 'same', same);
```

<!-- R: 3575 -->

The seed also decides every random step of the functions that use it: the folds of `bartmachine.kFoldCv`, the permutations of
`bartmachine.covImportanceTest` and `bartmachine.varSelectionByPermute`, and the models of `bartmachine.investigateVarImportance` and
`bartmachine.interactionInvestigator`. Calling one of them twice gives the same result; to see how much a result varies, use another seed. Without a
seed, models differ from run to run.

# Features for classification

The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are `Pima.te` of the R package MASS, which is under the GPL, so they are not in the
repository: `loadPima` downloads them from the Rdatasets collection the first time, and checks by their SHA-256 that they are the data of R's
vignette:

<!-- helper -->
```matlab
[X, y] = withoutField(loadPima(DATA), 'type');
fprintf('%d No, %d Yes\n', sum(strcmp(y, 'No')), sum(strcmp(y, 'Yes')));
```

A model for classification has the same settings except $q$ and $\nu$, as there is no $\sigma^2$. A response of two classes makes a classification
model; it predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor. The toolbox's target
is the second label in sorted order unless `'PositiveClass'` says otherwise, so we give `'PositiveClass', 'No'`. For classification, R's
`bartMachineCV` chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted probability and the 0/1
outcome), over $m \in \{50, 200\}$. Since bartMachine 2.3.0 a model for classification draws $k$ (`'SampleK'`); its draws are more autocorrelated, so
such a model keeps 1,500 posterior samples by default instead of 1,000, about as many effective draws as 1,000 with a fixed $k$. As $k$ is sampled, R
tries only $k = 2$, the start of every chain; the models of the folds have four chains here. `cvModelClassification` does this with
`bartmachine.kFoldCv` and `bartmachine.bartMachine`:

```matlab
[bart_machine_cv, best, cvStats] = cvModelClassification(X, y, 'No');
fprintf('the winner: k = %g, m = %d\n', best.K, best.NumTrees);
check(3627, 'k', best.K); check(3627, 'num_trees', best.NumTrees);
```

<!-- R: 3627 -->

R's summary of a classification model gives the largest split $\hat{R}$ of $f(x)$ at 50 training rows and the confusion matrix of the training data,
with the error rates of the rows and of the columns:

```matlab
showSummary(bart_machine_cv, 3638);
```

<!-- R: 3638 -->

The out-of-fold Brier score of each grid point, from the lowest:

```matlab
fprintf('k = %.1f, m = %3d: %.4f\n', cvStats');
check(3667, 'table', reshape(cvStats', 1, []));
```

<!-- R: 3667 -->

With $k$ drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little. A numeric response is a
regression unless `'Classification', true` is given; cellstr, string, categorical and logical responses are classes.

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes" (`'ProbRuleClass'` of `predictClass`, R's `prob_rule_class`). As R's vignette, we do so with a model of the default settings
(`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the threshold does not change the model, only its labels:

```matlab
bart_machine_07 = bartmachine.bartMachine(X, y, 'PositiveClass', 'No', 'Seed', 1, 'NumThreads', 4);
showSummary(bart_machine_07, 3707, 0.7);
```

<!-- R: 3707 -->

This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:

```matlab
cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 4, 'PositiveClass', 'No');
pNo = cv.Predictions(:, 1);
oos = bartmachine.classificationErrors(strcmp(y, 'No'), pNo);   % the counts, Brier score and log loss, by the engine as R's
confusion = confusionTable(oos.counts, {'No', 'Yes'});
brier = oos.brier_score;
logLoss = oos.log_loss;
fprintf('\nbrier_score %.7f, log_loss %.7f\n', brier, logLoss);
check(3739, 'table', reshape(confusion', 1, [])); check(3749, 'brier_score', brier); check(3749, 'log_loss', logLoss);
```

<!-- R: 3739 3749 -->

Probabilities of "No" and class labels:

```matlab
prob = predict(bart_machine_cv, rowsOf(X, 1:2));
labels = predictClass(bart_machine_cv, rowsOf(X, 1:2));
fprintf('%.3f %.3f\n', prob);
fprintf('%s %s\n', labels{:});
check(3770, 'prob', prob); check(3776, 'labels', labels);
```

<!-- R: 3770 3776 -->

In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-$R^2$, and the $p$ value is the
share of samples, again counting the model itself, with a *lower or equal* error. For `age`:

```matlab
ageTest = bartmachine.covImportanceTest(X, y, 'Covariates', 'age', 'PositiveClass', 'No', 'K', best.K, 'NumTrees', best.NumTrees, 'Seed', 1, ...
    'NumChains', 4);
fprintf('p = %.3f\n', ageTest.PValue);
check(3799, 'pval', ageTest.PValue);
bartmachine.plot(ageTest);
```

<!-- R: 3799 -->

Its effect, controlling for the other predictors, is not significant at the 5% level ($p = 8/101 \approx 0.079$): 7 of the 100 null samples, built
without the information in `age`, classify at least as well as the model. (R compares the errors after rounding them to three decimals, the toolbox
without rounding; they agree here.) Partial dependence is on the probit scale of the probability of "No", which falls with glucose roughly linearly:

```matlab
pdPlot(bart_machine_cv, X, 'glu', unique(quantile7(X.glu, levels)));
```

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

```matlab
ci = calcCredibleIntervals(bart_machine_cv, rowsOf(X, 1:2));
fprintf('%.3f %.3f\n', ci');
check(3847, 'ci', ci');
```

<!-- R: 3847 -->

`bartMachineGetPosterior` returns the draws of the probabilities.

Whether the probabilities mean what they say is checked by `checkCalibration` (see *Calibration* above). For classification it compares the predicted
probability of the target level with its observed share:

```matlab
calibration = checkCalibration(bart_machine_cv, X, 'Seed', 1);
disp(calibration)
t = calibration.Table;
check(3866, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 3866 -->

`location` compares the number of subjects with "No" with the sum of their probabilities, and `spread` is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.

The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.

## More than two classes

A response with $K > 2$ classes gives a multiclass model, chosen by `'MulticlassMethod'`. `sequential` fits $K-1$ probit models: in the order of
`'ClassOrder'` (by default that of the classes), model $k$ is fit to the records of classes $k, \ldots, K$ and gives
$q_k(\mathbf{x}) = P(Y = k \mid Y \ge k, \mathbf{x})$, so that $P(Y = k \mid \mathbf{x}) = q_k(\mathbf{x}) \prod_{j<k} (1 - q_j(\mathbf{x}))$. The
models have independent posteriors, so every combination of their draws is a posterior draw of the class probabilities. `probit_independent` (the
default) is the multinomial probit of Kindo, Wang and Peña (2016) with independent latent utilities $W_k \sim N(G_k(\mathbf{x}), 1)$, one sum of trees
per class and no reference class, and `probit` the multinomial probit with $K-1$ correlated utilities relative to `'ReferenceClass'` and their
covariance matrix (whose first diagonal element is 1), drawn from its full conditional in the parameterisation of McCulloch, Polson and Rossi (2000),
which keeps every step an exact Gibbs step. In every method each forest is updated by an ordinary BART step, so the Gibbs sampler draws from the exact
posterior. Predictions are a probability per row and class, the posterior draws also have one per draw, and credible intervals two ends per row and
class.

The example is the `iris` data (Fisher 1936), split by R into 100 training and 50 test rows. The probabilities of the classes setosa, versicolor and
virginica at three test rows:

```matlab
[X_iris, species] = withoutField(readCsv(fullfile(DATA, 'iris_train.csv')), 'Species');
[X_irisTest, speciesTest] = withoutField(readCsv(fullfile(DATA, 'iris_test.csv')), 'Species');
mcSequential = bartmachine.bartMachine(X_iris, species, 'MulticlassMethod', 'sequential', 'Seed', 1, 'NumChains', 1);
probabilities = predict(mcSequential, rowsOf(X_irisTest, [1 20 40]));
fprintf('%10s', mcSequential.Classes{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f\n', probabilities');
check(3915, 'probabilities', probabilities');
```
<!-- R: 3915 -->

and the share of misclassified test rows, the multiclass Brier score and the log loss:

```matlab
e = bartPredictForTestData(mcSequential, X_irisTest, speciesTest);
fprintf('misclassified %.3f, Brier score %.3f, log loss %.3f\n', e.misclassified, e.brier, e.log_loss);
check(3929, 'errors', [e.misclassified, e.brier, e.log_loss]);
```
<!-- R: 3929 -->

With `probit_independent` the same split gives misclassification 0.040, Brier score 0.068 and log loss 0.166, and with `probit` 0.040, 0.058 and
0.131. The calibration study compares the methods in five simulations and on seven real data sets with 3 to 26 classes. In the simulations they are
practically equally accurate. On most of the real data one of the two probit methods is the best of the three; `sequential` is on `iris` and
`wine_red`, by little. The fit of `sequential` also depends on the order of the classes: in the study, reversing the order changed the probabilities
on average about as much as moving the reference class of `probit` did, by 0.05 at most. `sequential` is the fastest and `probit_independent` the
slowest, as it has to integrate for the class probabilities; the difference matters most with many classes. The default is nevertheless
`probit_independent`, which treats all classes alike; `sequential` suits classes with a natural order (such as ordered categories) and large problems
where time matters, and `probit` a few classes whose alternatives may be correlated.

A fourth method, `logit`, is multinomial logistic regression with log-linear trees (Murray 2021):
$P(Y = k \mid \mathbf{x}) = f_k(\mathbf{x}) / \sum_l f_l(\mathbf{x})$, with a sum of trees for the logarithm of each $f_k$. It treats all classes
alike and needs no integration. On the same split:

```matlab
mcLogit = bartmachine.bartMachine(X_iris, species, 'MulticlassMethod', 'logit', 'Seed', 1, 'NumChains', 1);
e = bartPredictForTestData(mcLogit, X_irisTest, speciesTest);
fprintf('misclassified %.3f, Brier score %.3f, log loss %.3f\n', e.misclassified, e.brier, e.log_loss);
check(3964, 'errors', [e.misclassified, e.brier, e.log_loss]);
```
<!-- R: 3964 -->

In the calibration study it had a lower log loss than the default on five of the seven real data sets, but was slightly worse in six of seven
simulations, took longer, and with 26 classes its 95% credible intervals held the true probability only 90% of the time. So consider it when good
class probabilities matter most, and compare it with the default on your own data.

The functions that tune, test and explain a model work for multiclass models too, all computed in the engine. The cross-validation of hyperparameters
tries a grid of numbers of trees, $k$ and $\alpha$ by the out-of-fold class probabilities (by default their multiclass Brier score); the covariate
test compares the in-sample multiclass Brier score of the model with those of models fit with the covariates permuted (one test for all classes); the
partial dependence is that of every class probability, one panel per class; and the convergence diagnostics report $\hat{R}$ and the effective sample
size of the number of leaves of every forest and of every class probability at the rows they check.

The grid, with $k$, the number of trees, the Brier score and the log loss, the best setting first:

```matlab
[~, irisCv] = bartmachine.bartMachineCV(X_iris, species, 'NumTreesCvs', [20 50], 'KCvs', [1 2], 'KFolds', 3, 'Seed', 1, 'NumChains', 1);
irisStats = irisCv.CvStats;
irisStats = [irisStats.k, irisStats.num_trees, irisStats.brier_score, irisStats.log_loss]';
fprintf('k num_trees brier_score log_loss\n');
fprintf('%d %9d %11.3f %8.3f\n', irisStats);
check(3995, 'cv_stats', irisStats);
```
<!-- R: 3995 -->

The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:

```matlab
mcDefault = bartmachine.bartMachine(X_iris, species, 'Seed', 1, 'NumChains', 1);
measures = fieldnames(X_iris);   % Sepal.Length, Sepal.Width, Petal.Length, Petal.Width
pd = pdPlot(mcDefault, X_iris, measures{3}, quantile7(X_iris.(measures{3}), [0.1 0.5 0.9]), 'Plot', false);
average = squeeze(mean(pd.Averages, 2));   % values x classes
fprintf('%10s', mcDefault.Classes{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f\n', average');
check(4008, 'pd', average');
```
<!-- R: 4008 -->

And the $p$-value of the test of the petal width:

```matlab
widthTest = bartmachine.covImportanceTest(X_iris, species, 'Covariates', measures(4), 'NumPermutations', 20, 'Seed', 1, 'NumChains', 1);
fprintf('%.8f\n', widthTest.PValue);
check(4021, 'p_value', widthTest.PValue);
```
<!-- R: 4021 -->

All 20 models with the petal width permuted fit the training data worse than the model (the smallest possible p-value with 20 permutations, 1/21).

## Ordinal responses

An ordered response with three or more levels gives a cumulative probit model: level $k$ is observed when
$c_{k-1} < f(\mathbf{x}) + \varepsilon \le c_k$, $\varepsilon \sim N(0, 1)$, with $c_1 = 0$ (the trees carry the location). The latent variables are
drawn between their cutpoints, and the cutpoints by a random-walk Metropolis step on the logarithms of their gaps with the latent variables integrated
out (Cowles 1996). The probit link is the default. `'OrdinalLink', 'cloglog'` gives instead the cumulative complementary log-log model,
$P(y \le k) = 1 - \exp(-\exp(c_k - f(\mathbf{x})))$, as in Alam and Linero (2025): the sampler draws for each row a latent exponential time with rate
$\lambda(\mathbf{x}) = e^{-f(\mathbf{x})}$ between $e^{c_{k-1}}$ and $e^{c_k}$, and the trees' leaves are the logarithms of gamma-distributed factors
of $\lambda$, so every step is a conjugate Gibbs or Metropolis step. The link matters mostly for the intervals: on data simulated with one link, the
95% intervals of the class probabilities of the model with the other link cover too little, most of all in the outermost levels, and the more so the
more data there are, while they are conservative with the right link. The log loss barely differs, so it is a poor guide to the link; the error of the
probabilities differs more, and increasingly with $n$.

`bartmachine.bartMachineOrdinal` fits these models. Here a grade from poor to excellent rises with `x1` (500 rows drawn by R with `set.seed(3)`). The
probabilities of the four levels at a low and a high `x1`:

```matlab
[X_grades, grade] = withoutField(readCsv(fullfile(DATA, 'ordinal.csv')), 'y');
gradeLevels = {'poor', 'fair', 'good', 'excellent'};
ordinal = bartmachine.bartMachineOrdinal(X_grades, grade, 'Levels', gradeLevels, 'Seed', 3, 'NumChains', 1);
ofLevels = predict(ordinal, struct('x1', [0.1; 0.9], 'x2', [0.5; 0.5]));
fprintf('%10s', gradeLevels{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f%10.3f\n', ofLevels.class_probs');
check(4060, 'probabilities', ofLevels.class_probs');
```
<!-- R: 4060 -->

The posterior means of the cutpoints, which `getCutpoints` gives:

```matlab
cutpoints = mean(getCutpoints(ordinal), 1);
fprintf('%.2f ', cutpoints); fprintf('\n');
check(4075, 'cutpoints', cutpoints);
```
<!-- R: 4075 -->


# Models built on the fits

bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART models to them and summarizes their posterior draws,
all in the C++ engine, so the same models are in every language: in MATLAB `bartmachine.bartMachineCausal`, `bartMachineSurvival`,
`bartMachineCompetingRisks`, `bartMachineRecurrent` and `bartMachineHurdle`. Each takes the covariates, its responses, the options of
`bartmachine.bartMachine` that set the prior and the chains (`'NumTrees'`, `'NumSamples'`, `'Seed'`, ...), with the same defaults (but the sparse
prior, which is off for causal effects), and options of its own, and gives a `bartmachine.WrapperModel`, whose results are structs with a field per
name of R. Their files are version 3 of the model file, which R reads too. As above, `'NumChains', 4` stands for R's 4 cores.

## Causal effects

The effects are estimated as Hill (2011) proposed: the response surface $f(\mathbf{x}, z)$ is a BART model with the treatment as one more covariate,
every unit is predicted under treatment and under control, and the differences $f(\mathbf{x}_i, 1) - f(\mathbf{x}_i, 0)$ of the posterior draws are
draws of the individual effects. Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect
on the treated (ATT) and on the controls (ATC); they are averages over the units in the data, the conditional average effects of R's bartCause. The
estimated propensity score as a covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho
2020). A binary response is fit by classification (`'Binary'`), and the effects are then differences of probabilities.

A binary treatment $z$ whose effect grows with $x_2$, and a confounder $x_1$ that drives both the treatment and the response (500 rows drawn by R with
`set.seed(1)`, in `data/causal.csv`). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
propensity score is far from those of the other group are flagged (the rule "sd"):

```matlab
causalData = readCsv(fullfile(DATA, 'causal.csv'));
causal = bartmachine.bartMachineCausal(struct('x1', causalData.x1, 'x2', causalData.x2), causalData.z, causalData.y, 'Seed', 1, 'NumChains', 4);
s = summaryValues(causal);
fprintf('n = %d (%d treated), propensity score as covariate: estimated\n', s.num_units, s.num_treated);
fprintf('overlap rule "sd" flags %d units\n', s.num_flagged);
estimates = [s.estimates, s.num_averaged(:)];   % ATE, ATT, ATC: estimate, sd, lower, upper, n
names = {'ATE', 'ATT', 'ATC'};
for i = 1:3, fprintf('%s %8.3f %8.4f %8.3f %8.3f %4d\n', names{i}, estimates(i, :)); end
check(4120, 'estimates', reshape(estimates', 1, [])); check(4120, 'treated', s.num_treated); check(4120, 'flagged', s.num_flagged);
```

<!-- R: 4120 -->

The effect of the treatment is $1 + x_2$, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits;
`estimates(causal)` gives them as a table (a struct in Octave), here printed with broom's names:

```matlab
fprintf('%-4s %10s %10s %10s %10s %4s\n', 'term', 'estimate', 'std.error', 'conf.low', 'conf.high', 'n');
for i = 1:3, fprintf('%-4s %10.7g %10.7g %10.7g %10.7g %4d\n', names{i}, estimates(i, :)); end
check(4153, 'tidy', reshape(estimates', 1, []));
```

<!-- R: 4153 -->

`predict(causal, X)` gives the individual effects at new rows, and `fitResults(causal)` those at the training rows (`cate_mean`, `cate_lower`, ...)
and their draws (`cate_draws`).

Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause (`'OverlapRule'`: `'sd'` or `'chisq'`), and are left out
of the averages with `'ExcludeFlagged', true`.

The sparse prior (see *Informed prior information on covariates*), the default of the other models, is off here (`'Sparse', false`), in the model of
the response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the
prior can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at
their stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is
large, so set `'Sparse', true` if you expect one of the two. When treatment was more likely for units with a higher expected response, the default
overestimated absent and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.

```
Average effect  Sparse prior            Bias   RMSE  Coverage   Found
---------------------------------------------------------------------
0               off (default)  0.025 (0.005)  0.176     96.4%    3.6%
                on             0.016 (0.003)  0.112     99.2%    0.8%
0.5             off (default) -0.010 (0.005)  0.185     95.1%   72.7%
                on            -0.060 (0.006)  0.211     92.4%   51.6%
1.5             off (default) -0.019 (0.006)  0.190     95.3%  100.0%
                on            -0.014 (0.005)  0.177     95.9%   99.8%
```

Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates (`calibration/causal/small_effects/` in the
repository).

**Checking the assumptions.** An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
covariates that the adjustment balances, and no unmeasured confounder. `checkCausalAssumptions` looks at the first two, and says for the third, which
no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average effect
(ATE), and the observed covariates as benchmarks:

```matlab
assumptions = checkCausalAssumptions(causal, struct('x1', causalData.x1, 'x2', causalData.x2), 'Seed', 1, 'Plot', false);
b = assumptions.Balance;
fprintf('%9s %12s %19s\n', 'covariate', 'difference', 'weighted_difference');
for i = 1:2, fprintf('%9s %12.9f %19.9f\n', b.covariate{i}, b.difference(i), b.weighted_difference(i)); end
check(4199, 'balance', [b.difference, b.weighted_difference]');

s = assumptions.Sensitivity;
ate = [s.estimate(1), s.lower(1), s.strength_estimate(1), s.strength_interval(1)];   % the first row: ATE
fprintf('\n%8s %8s %17s %17s\n', 'estimate', 'lower', 'strength_estimate', 'strength_interval');
fprintf('%8.7g %8.7g %17.7g %17.7g\n', ate);
check(4208, 'sensitivity', ate);

b = assumptions.Benchmarks;
fprintf('\n%9s %11s %9s %11s\n', 'covariate', 'difference', 'effect', 'bias');
for i = 1:2, fprintf('%9s %11.8f %9.7f %11.8f\n', b.covariate{i}, b.difference(i), b.effect(i), b.bias(i)); end
check(4216, 'benchmarks', [b.difference, b.effect, b.bias]');
plot(assumptions, 'sensitivity');
```
<!-- R: 4199 4208 4216 -->

The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
it is. Before weighting, the means of $x_1$ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves
0.07, below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much
its response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations *and*
change the response by 0.75 standard deviations for each of its own. The observed $x_1$ has 0.61 and 0.53, so a confounder stronger than the strongest
observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.

In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
points are the observed covariates.

## Bayesian causal forests

`bartmachine.bartMachineBcf` fits the Bayesian causal forest of Hahn, Murray and Carvalho (2020),
$Y = \mu(\mathbf{x}, \hat\pi) + b(\mathbf{x})Z + \varepsilon$ for a binary treatment $Z$, in one Gibbs sampler with two forests. The forest of the
effect $b(\mathbf{x})$ has 50 shallow trees ($\alpha = 0.25$, $\beta = 3$), and its leaf updates weight each row by $Z^2$, so only treated rows inform
it. The propensity score $\hat\pi$, estimated by a probit bartMachine unless it is given, is a predictor of $\mu$. In R the function for causal
effects offers it too, as `method = "bcf"`; here it is this function that gives the same results.

On the data of *Causal effects*, $f(\mathbf{x}, 0) = \mu(\mathbf{x})$ and $f(\mathbf{x}, 1) = \mu(\mathbf{x}) + b(\mathbf{x})$, whose second forest
shrinks the effect toward homogeneity. The averages and the overlap flags are as there:

```matlab
causalAgain = readCsv(fullfile(DATA, 'causal.csv'));
bcf = bartmachine.bartMachineBcf(rmfield(causalAgain, {'z', 'y'}), causalAgain.z, causalAgain.y, 'Seed', 1, 'NumChains', 4);
disp(bcf);
bcfValues = summaryValues(bcf);
check(4252, 'estimates', [bcfValues.estimates, bcfValues.num_averaged(:)]'); check(4252, 'treated', bcfValues.num_treated);
check(4252, 'flagged', bcfValues.num_flagged);
```
<!-- R: 4252 -->

The second example has the true propensity scores (500 rows drawn by R with `set.seed(5)`). The 0.025, 0.5 and 0.975 quantiles of the draws of the
average effect:

```matlab
bcfData = readCsv(fullfile(DATA, 'bcf.csv'));
forest = bartmachine.bartMachineBcf(rmfield(bcfData, {'propensity', 'z', 'y'}), bcfData.z, bcfData.y, 'Propensity', bcfData.propensity, 'Seed', 5, 'NumChains', 1);
ate = quantile7(getfield(summaryValues(forest), 'ate_draws'), [0.025 0.5 0.975]);
fprintf('%.2f ', ate); fprintf('\n');
check(4284, 'ate', ate);
```
<!-- R: 4284 -->

`bcfEffects` gives the effects at new rows:

```matlab
effects = bcfEffects(forest, struct('x1', [0.5; 0.5], 'x2', [0.1; 0.9]), 'Propensity', [0.5; 0.5]);
fprintf('%.2f ', effects.cate_mean); fprintf('\n');
check(4299, 'effects', effects.cate_mean);
```
<!-- R: 4299 -->

The true average effect over the rows is about 2, and the true effects at the two new rows are 1.2 and 2.8.

## Survival times

Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them (`'NumTimePoints'`), form
a grid $t_1 < \dots < t_K$. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then
and 0 otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard
$h(t_j \mid \mathbf{x}) = \Phi(f(t_j, \mathbf{x}))$ without assuming proportional hazards, and every posterior draw of $f$ gives one of the survival
function $S(t_j \mid \mathbf{x}) = \prod_{l \leq j} (1 - h(t_l \mid \mathbf{x}))$.

The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like
`Pima.te` (by `loadLung`; its column `ph.ecog` is `ph_ecog` here); as in R, the rows with a missing value in the five columns used are left out, and
the event is `status == 2`. The model is a discrete-time probit model on a grid of 20 times, with the time as a covariate:

```matlab
lung = loadLung(DATA);
keep = ~isnan(lung.time) & ~isnan(lung.status) & ~isnan(lung.age) & ~isnan(lung.sex) & ~isnan(lung.ph_ecog);
lungX = struct('age', lung.age(keep), 'sex', lung.sex(keep), 'ph_ecog', lung.ph_ecog(keep));
surv = bartmachine.bartMachineSurvival(lungX, lung.time(keep), double(lung.status(keep) == 2), 'NumTimePoints', 20, 'Seed', 1, 'NumThreads', 4);
curves = predict(surv, struct('age', [62; 62], 'sex', [1; 2], 'ph_ecog', [1; 1]), 'RmstHorizon', 365);
fprintf('%7g', curves.times(1:6)); fprintf('\n');
fprintf('%7.3f%7.3f%7.3f%7.3f%7.3f%7.3f\n', curves.survival_mean(1:6, :));
check(4325, 'times', curves.times(1:6)); check(4325, 'survival', reshape(curves.survival_mean(1:6, :), 1, []));
```

<!-- R: 4325 -->

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:

```matlab
medianSurvival = [curves.median_estimate, curves.median_lower, curves.median_upper];
disp(medianSurvival)
check(4340, 'median', reshape(medianSurvival', 1, []));
```

<!-- R: 4340 -->

The restricted mean survival time up to 365 days, the expected days alive in the first year:

```matlab
rmst = [curves.rmst_mean, curves.rmst_sd, curves.rmst_lower, curves.rmst_upper];
disp(round(10 * rmst) / 10)
check(4348, 'rmst', reshape(rmst', 1, []));
```

<!-- R: 4348 -->

The hazard ratio of women to men (`bartMachineHazardRatio`) compares the average hazard over all patients as women with that over all patients as men,
at every time of the grid and over the whole grid (the last row, R's row "average", shown here):

```matlab
women = lungX; women.sex(:) = 2;
men = lungX; men.sex(:) = 1;
hr = bartMachineHazardRatio(surv, women, men);
average = [hr.mean(end), hr.median(end), hr.lower(end), hr.upper(end)];
disp(average)
check(4367, 'average', average);
```

<!-- R: 4367 -->

Women die at about two thirds of the rate of men.

**Checking the predictions.** `checkSurvivalPredictions` predicts every patient out of fold and compares with what happened:

```matlab
survivalCheck = checkSurvivalPredictions(surv, lungX, 'Seed', 1, 'Plot', false);
disp(survivalCheck)
s = survivalCheck.Summary;   % the concordance, the Brier score, that of the Kaplan-Meier curve, and the scaled one
check(4380, 'concordance', [s.estimate(1), s.lower(1), s.upper(1)]); check(4380, 'brier', s.estimate(2:4));
g = survivalCheck.RiskGroups;
check(4380, 'risk_groups', [g.n, g.observed, g.expected, g.statistic, g.p_value]');
```
<!-- R: 4380 -->

The concordance index (Harrell, Lee and Mark 1996) is the share of the pairs of patients whose order the model predicts, where 0.5 is chance. The
Brier score, averaged over time and weighted for censoring (Graf et al. 1999), is 5% lower than that of the Kaplan-Meier curve as everyone's
prediction. So three covariates say something about survival in these data, but not much. The number of deaths is right on the whole, but the model
may separate the risk groups somewhat too much: fewer deaths than expected at the highest risk and more in the middle, neither significant at 5%. A
plot shows the predicted curves of the groups with their Kaplan-Meier curves. The function also takes regression models with right-censored times, but
not competing risks or recurrent events.

## Competing risks and recurrent events

Two models for events beyond a single survival time: events of several types, the first of which ends the time at risk, and events that can happen
again.

### Competing risks

The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
independent and their draws can be paired.

With causes 1, ..., C of the event (and 0 for censoring), a forest per cause $c$ gives the probability of an event of cause $c$ at each time for the
subjects at risk who had none of the events of causes $1, \ldots, c - 1$ there (as R's `bart_machine_competing_risks`); the cumulative incidence of
each cause follows (`incidence_mean` of `predict`: a row per grid time, and a column per row of the new data and cause, cause after cause). 400
subjects with two causes whose hazards grow with $x_1$ and $x_2$ (drawn by R with `set.seed(2)`), at the 5th, 10th and 15th grid times:

```matlab
risksData = readCsv(fullfile(DATA, 'competing_risks.csv'));
risks = bartmachine.bartMachineCompetingRisks(struct('x1', risksData.x1, 'x2', risksData.x2), risksData.time, risksData.cause, 'NumTimePoints', 15, ...
    'Seed', 1, 'NumChains', 4);
pred = predict(risks, struct('x1', [0.9; 0.1], 'x2', [0.1; 0.9]));
at = [5 10 15];
event1 = pred.incidence_mean(at, 1:2)';   % rows of the new data x grid times
event2 = pred.incidence_mean(at, 3:4)';
fprintf('event_1\n'); disp(round(1000 * event1) / 1000)
fprintf('event_2\n'); disp(round(1000 * event2) / 1000)
check(4419, 'times', pred.times(at)); check(4419, 'event_1', reshape(event1', 1, [])); check(4419, 'event_2', reshape(event2', 1, []));
```

<!-- R: 4419 -->

### Recurrent events

Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. Its running sum over the records of a subject is the expected number of events up to that time given the history.

200 subjects followed for 20 to 60 days, with events whose daily probability grows with $x$ (drawn by R with `set.seed(3)`; the days of the events are
in `data/recurrent_events.csv`). The model is a probit model of the intensity on the person-days, with the time, the number of earlier events and the
time since the last as covariates; the expected numbers of events per subject follow:

```matlab
subjects = readCsv(fullfile(DATA, 'recurrent.csv'));
events = readCsv(fullfile(DATA, 'recurrent_events.csv'));
eventTimes = arrayfun(@(i) events.time(events.subject == i), (1:numel(subjects.x))', 'UniformOutput', false);
recurrent = bartmachine.bartMachineRecurrent(struct('x', subjects.x), eventTimes, subjects.end_time, 'Seed', 1, 'NumChains', 4);
expected = predict(recurrent, struct('x', subjects.x), eventTimes, subjects.end_time);
observed = cellfun(@numel, eventTimes);
recurrentTable = [subjects.x(1:3), subjects.end_time(1:3), observed(1:3), expected.expected_mean(1:3), expected.expected_sd(1:3), ...
    expected.expected_lower(1:3), expected.expected_upper(1:3)];
disp(round(1000 * recurrentTable) / 1000)
check(4456, 'table', reshape(recurrentTable', 1, []));
```

<!-- R: 4456 -->

## Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model (`bartmachine.bartMachineHurdle`) fits two forests, as in the two-part models of Linero et al.
(2020): probit BART of whether $y > 0$, with probability $p(\mathbf{x})$, and BART regression of $\log y$ (the log scale is the default) on the rows
with $y > 0$, with mean $\mu(\mathbf{x})$ and error variance $\sigma^2$. Each pair of posterior draws gives a draw of the mean response
$p(\mathbf{x}) \exp(\mu(\mathbf{x}) + \sigma^2 / 2)$ and one from the posterior predictive distribution, which is zero with probability
$1 - p(\mathbf{x})$ and log-normal otherwise.

500 rows whose response is 0 with a probability that falls with $x_1$ (drawn by R with `set.seed(4)`):

```matlab
hurdleData = readCsv(fullfile(DATA, 'hurdle.csv'));
hurdle = bartmachine.bartMachineHurdle(struct('x1', hurdleData.x1, 'x2', hurdleData.x2), hurdleData.y, 'Seed', 1, 'NumChains', 4);
h = predict(hurdle, struct('x1', [0.1; 0.9], 'x2', [0.5; 0.5]));
hurdleTable = [h.mean, h.lower, h.upper, h.pi_lower, h.pi_upper, h.prob_zero, h.positive_mean];
fprintf('y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean\n');
disp(round(1000 * hurdleTable) / 1000)
check(4490, 'summary', reshape(hurdleTable', 1, []));
fprintf(['y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for ' ...
         'both rows, which have a zero with probability %.3f and %.3f.\n'], h.prob_zero);
```

<!-- R: 4490 -->

## Prior weights, constraints and missing values

The models add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector
with a weight per column of the covariates gives the added columns weight 1; `'AddedWeights'` sets theirs too. An added column that no group of
`'InteractionConstraints'` names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the covariates
and the hazard with time. A group may also name an added column (by its name, or by its number after the covariates), which then belongs to the groups
that name it only. Missing values in the covariates are handled by the trees as in plain models (Kapelner and Bleich 2015), in the propensity model
and the person-time records too.

The options of the forests apply to every forest of a model: missing values in the covariates (`'UseMissingData'`, `'MissingIndicators'`), prior
weights (`'CovPriorVec'`) and interaction constraints, which may name the columns that the model adds (here `propensity_score` and `treatment`). 500
rows with a constant effect of 1.5, of which a quarter miss $x_2$ (drawn by R with `set.seed(5)`); with the treatment in a group of its own, the
effect cannot depend on the covariates, and the individual effects are all the same (the last line, their smallest and largest posterior means):

```matlab
optionsData = readCsv(fullfile(DATA, 'wrapper_options.csv'));
causal = bartmachine.bartMachineCausal(struct('x1', optionsData.x1, 'x2', optionsData.x2), optionsData.z, optionsData.y, 'Seed', 1, 'NumChains', 4, ...
    'UseMissingData', true, 'InteractionConstraints', {{'x1', 'x2', 'propensity_score'}, {'treatment'}});
s = summaryValues(causal);
estimates = [s.estimates, s.num_averaged(:)];
disp(estimates)
check(4533, 'estimates', reshape(estimates', 1, []));
f = fitResults(causal);
fprintf('%.7g %.7g\n', min(f.cate_mean), max(f.cate_mean));
check(4551, 'range', [min(f.cate_mean), max(f.cate_mean)]);
```

<!-- R: 4533 4551 -->

# Calibration and other packages

R's vignette introduces here the other BART packages of R and summarizes a study that checks the accuracy and the calibration of the intervals of
bartMachine and of those packages. The study, which needs R and those packages, is in the repository's `calibration-report.md`.

# Interoperability

## Other languages

R's vignette moves the model of *Model persistence across sessions and languages* between languages: R saves it and writes the first four rows of its
data to `x_new.csv` with `write.csv`, which writes 15 significant digits, and every language predicts from that file the same four numbers, which
differ a little from those of the saved model above because the rows were rounded. Here the rows are written as `write.csv` writes them, and read
back:
```matlab
friedmanX = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
csvFile = [tempname() '.csv'];
names = fieldnames(friedmanX)';
out = fopen(csvFile, 'w');   % R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE): 15 significant digits
fprintf(out, '%s\n', strjoin(names, ','));
for i = 1:4
    fprintf(out, '%s\n', strjoin(cellfun(@(n) sprintf('%.15g', friedmanX.(n)(i)), names, 'UniformOutput', false), ','));
end
fclose(out);
demo = bartmachine.bartMachineLoad(modelFile);   % the file of bart_machine_save, from R or any other language
yNew = predict(demo, readCsv(csvFile));
fprintf('%.6f ', yNew); fprintf('\n');
check(5307, 'y_hat', yNew');
delete(csvFile); delete(modelFile);
```

<!-- R: 5307 -->

# Discussion

The toolbox brings the engine of the R package to MATLAB and Octave, with the same models, the same numbers and the same files. What R adds on top of
the engine is mostly a few lines of MATLAB, as this page shows. Every function of R's package has a counterpart in the toolbox, under R's name in the
style of MATLAB; `bindings/LANGUAGES.md` in the repository lists them, and the few things that only R has, such as drawing every tree to a file and
the plots of `check_assumption_independence`.

The numbers of this vignette are written for `check_vignette.py` when the environment variable `BARTMACHINE_VIGNETTE_NUMBERS` names a file:
<!-- helper -->
```matlab
target = getenv('BARTMACHINE_VIGNETTE_NUMBERS');
if ~isempty(target)
    fid = fopen(target, 'w'); fprintf(fid, '%s', jsonencode(VIGNETTE_NUMBERS)); fclose(fid);
end
```

## Future work

R's vignette ends with what is planned for bartMachine; the versions and their order are a plan and may change, and `ROADMAP.md` in the repository has
the details and the current state. New models will be optional: unless they are turned on, the engine keeps fitting the model described here. R's
package and those of the other languages already have quantile BART, errors from a Dirichlet-process mixture, and log-linear trees for counts and for
many classes. Soft splits are a research project. Predictions can already use a GPU, with a library that is built separately (`gpu/README.md` in the
repository); it is off by default, and models are always fitted on the CPU. Prebuilt libraries and tests on AMD and Apple GPUs are planned for version
2.5.0.



<!-- theory appendix -->
# Sampling to Modify Tree Structure

This section provides details on the implementation of Equation (3) (steps 1, 3, ..., $2m-1$), the Metropolis-Hastings step for sampling new trees. Recall from Section *Posterior Distribution and Prediction* that trees can be altered via growing new child nodes from an existing terminal node, pruning two terminal nodes such that their parent becomes terminal, or changing the splitting rule in a node.

Below is the Metropolis ratio (Gelman et al. 2004, 291) where the parameter sampled is the tree and the data are the responses unexplained by other trees denoted by $\boldsymbol{R}$. We denote the new, proposal tree with an asterisk and the original tree without the asterisk.

$$\begin{aligned}
r = \frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} \frac{\mathbb{P}\left(\mathcal{T}_{*}~|~\boldsymbol{R}, \sigma^2\right)}{\mathbb{P}\left(\mathcal{T}_{}~|~\boldsymbol{R}, \sigma^2\right)}.
\end{aligned}\tag{8}$$

We accept a draw from the posterior distribution of trees if a draw from a standard uniform distribution is less than the value of $r$. Immediately we note that it is difficult (if not impossible) to calculate the posterior probabilities for the trees themselves. Instead, we employ Bayes' rule,

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{}~|~\boldsymbol{R}, \sigma^2\right) = \frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right) \mathbb{P}\left(\mathcal{T}_{}~|~\sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\sigma^2\right)},
\end{aligned}$$

and plug the result into Equation (8) to obtain:

$$\begin{aligned}
r &=& \underbrace{\frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)}}_{\text{transition ratio}} ~~~\times~~~ \underbrace{\frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)}}_{\text{likelihood ratio}} ~~~\times \underbrace{\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)}}_{\text{tree structure ratio}}.
\end{aligned}$$

Note that the probability of the tree structure is independent of $\sigma^2$.

The goal of this section is to explicitly calculate $r$ for all possible tree proposals --- GROW, PRUNE and CHANGE. For each proposal, the calculations are organized into separate sections detailing each of the three ratios --- transition, likelihood and tree structure. Note that our actual implementation uses the following expressions in log form for numerical accuracy.

## Grow Proposal

### Transition Ratio

Transitioning from the original tree to a new tree involves growing two child nodes from a current terminal node:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) &=& \mathbb{P}\left(\text{GROW}\right) \mathbb{P}\left(\text{selecting $\eta$ to grow from}\right) \times \\ \nonumber
&& \mathbb{P}\left(\text{selecting the $j$th attribute to split on}\right) \times \\ \nonumber
&& \mathbb{P}\left(\text{selecting the $i$th value to split on}\right) \\ \nonumber
&=& \mathbb{P}\left(\text{GROW}\right) \frac{1}{|\mathcal{G}(\mathcal{T}_{})|} \frac{1}{p_{\text{adj}}(\eta)} \frac{1}{n_{j\cdot\text{adj}}(\eta)}.
\end{aligned}\tag{9}$$

A terminal node is *growable* if it has at least two observations and some predictor has two or more distinct values among them; we write $g(\eta) = 1$ if $\eta$ is growable and $g(\eta) = 0$ otherwise, and $\mathcal{G}(\mathcal{T}_{})$ for the set of growable terminal nodes of $\mathcal{T}_{}$. We choose one of the $|\mathcal{G}(\mathcal{T}_{})|$ growable terminal nodes uniformly, which we denote the $\eta$th node, and then we pick an attribute and split point. $p_{\text{adj}}(\eta)$ denotes the number of predictors left available to split on. This can be less than $p$ if certain predictors do not have two or more unique values once the data reaches the $\eta$th node. For example, this regularly occurs if a dummy variable was split on in some node higher up in the lineage. $n_{j\cdot\text{adj}}(\eta)$ denotes the number of *unique* values left in the $p$th attribute after adjusting for parents' splits.

Transitioning from the new tree back to the original tree involves pruning that node:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right) = \mathbb{P}\left(\text{PRUNE}\right) \mathbb{P}\left(\text{selecting $\eta$ to prune from}\right) =  \mathbb{P}\left(\text{PRUNE}\right)\frac{1}{w_2^*},
\end{aligned}$$

where $w_2^*$ denotes the number of second generation internal nodes (nodes with two terminal child nodes) in the new tree. Thus, the full transition ratio is:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{\mathbb{P}\left(\text{PRUNE}\right)}{\mathbb{P}\left(\text{GROW}\right)} \frac{|\mathcal{G}(\mathcal{T}_{})| ~ p_{\text{adj}}(\eta)~ n_{j\cdot\text{adj}}(\eta)}{w_2^*}.
\end{aligned}$$

Here $\mathbb{P}\left(\text{GROW}\right)$ is the probability of proposing a GROW step at $\mathcal{T}_{}$: a tree that is a single root node always proposes GROW, so $\mathbb{P}\left(\text{GROW}\right) = 1$ there, and otherwise it is the first element of `mhprobsteps`; $\mathbb{P}\left(\text{PRUNE}\right)$ is the second element. Note that when no terminal node is growable, the step is automatically rejected.

### Likelihood Ratio

To calculate the likelihood, the tree structure determines which responses fall into which of the $b$ terminal nodes. Thus,

$$\begin{aligned}
\mathbb{P}\left(R_1, \ldots, R_n~|~\mathcal{T}_{}, \sigma^2\right) = \prod_{\ell=1}^{b} \mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right),
\end{aligned}$$

where each term on the right hand side is the probability of responses in one of the $b$ terminal nodes, which are independent by assumption. The $R_\ell$'s denote the data in the $\ell$th terminal node and where $n_\ell$ denotes how many observations are in each terminal node and $n = \sum_{\ell=1}^b n_\ell$.

We now find an analytic expression for the node likelihood term. Remember, if the mean in each terminal node, which we denote $\mu_\ell$, was known, then we would have $R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}\,|\, \mu_\ell \sigma^2~~{\buildrel \text{iid} \over \sim}~$ $\mathcal{N}\left(\mu_\ell,\,\sigma^2\right)$. BART requires $\mu_\ell$ to be integrated out, allowing the Gibbs sampler in Equation (3) to avoid dealing with jumping between continuous spaces of varying dimensions (Chipman, George, and McCulloch 2010, 275). Recall that one of the BART model assumptions is a prior on the average value of $\mu \sim \mathcal{N}\left(0,\,\sigma^2_\mu\right)$ and thus,

$$\begin{aligned}
\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) = \int_\mathbb{R}\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\mu_\ell, \sigma^2\right) \mathbb{P}\left(\mu_\ell; \sigma^2_\mu\right) d\mu_\ell,
\end{aligned}$$

which can be shown via completion of the square or convolution to be

$$\begin{aligned}
\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) &=& \frac{1}{\left(2\pi\sigma^2\right)^{n_\ell / 2}} \sqrt{ \frac{\sigma^2}{\sigma^2+ n_\ell \sigma^2_\mu}}  \times \\ 
&& \text{exp}\left(-\frac{1}{2\sigma^2} \left(\sum_{i=1}^{n_\ell} \left(R_{\ell_i} - \bar{R}_\ell\right)^2 - \frac{\bar{R}_\ell^2 n_\ell^2}{n_\ell + \frac{\sigma^2}{\sigma^2_\mu}}+ n_\ell \bar{R}_\ell^2\right)\right), \nonumber
\end{aligned}\tag{10}$$

where $\bar{R}_\ell$ denotes the mean response in the node and $R_{\ell_i}$ denotes the observations $i=1\ldots n_\ell$ in the node.

Since the likelihoods are solely determined by the terminal nodes, the proposal tree differs from the original tree by only the selected node to be grown, denoted by $\ell$, which becomes two children after the GROW step denoted by $\ell_L$ and $\ell_R$. Hence, the likelihood ratio becomes:

$$\begin{aligned}
&& \frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)} = \frac{\mathbb{P}\left(R_{\ell_{L,1}}, \ldots, R_{\ell_{L, n_{\ell,L}}}~|~\sigma^2\right) \mathbb{P}\left(R_{\ell_{R,1}}, \ldots, R_{R,\ell_{n_{\ell,R}}}~|~\sigma^2\right)}{\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right)}.
\end{aligned}\tag{11}$$

Plugging Equation (10) into Equation (11) three times yields the ratio for the GROW step:

$$\begin{aligned}
 \sqrt{\frac{\sigma^2\left(\sigma^2+ n_\ell \sigma^2_\mu\right)}{\left(\sigma^2+ n_{\ell_L} \sigma^2_\mu\right)\left(\sigma^2+ n_{\ell_R} \sigma^2_\mu\right)}}~~\text{exp}\left(\frac{\sigma^2_\mu}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{\ell_L}} R_{\ell_L, i}\right)^2}{\sigma^2+ n_{\ell_L}\sigma^2_\mu} + \frac{\left(\sum_{i=1}^{n_{\ell_R}} R_{\ell_R, i}\right)^2}{\sigma^2+ n_{\ell_R}\sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell}} R_{\ell, i}\right)^2}{\sigma^2+ n_\ell \sigma^2_\mu}\right)\right),
\end{aligned}$$

where $n_{\ell_L}$ and $n_{\ell_R}$ denote the number of data points in the newly grown left and right child nodes.

### Tree Structure Ratio

In Section *Priors and Likelihood* we discussed the prior on the tree structure (where the splits occur) as well as the tree rules. For the entire tree,

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{}\right) &=& \prod_{\eta \in H_{\text{terminals}}} \left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta\right)\right)^{g(\eta)}  \prod_{\eta \in H_{\text{internals}}} \mathbb{P}_{\text{SPLIT}}\left(\eta\right) \prod_{\eta \in H_{\text{internals}}} \mathbb{P}_{\text{RULE}}\left(\eta\right),
\end{aligned}$$

where $H_{\text{terminals}}$ denotes the set of terminal nodes and $H_{\text{internals}}$ denotes the internal nodes. A terminal node that is not growable cannot split, so it splits with probability zero and contributes the factor 1 (Chipman, George, and McCulloch 2010). This $\mathbb{P}\left(\mathcal{T}_{}\right)$ is the distribution of the trees grown by splitting each node with probability $\mathbb{P}_{\text{SPLIT}}\left(\eta\right)$ if it can be split.

Recall that the probability of splitting on a given node $\eta$ is $\mathbb{P}_{\text{SPLIT}}\left(\eta\right) = \alpha / \left(1 + d_\eta\right)^{\beta}$. The probability is controlled by two hyperparameters, $\alpha$ and $\beta$, and $d_\eta$ is the depth (number of parent generations) of node $\eta$. When assigning a rule, recall that BART picks from all available attributes and then from all available unique split points. Using the notation from the transition ratio section, $\mathbb{P}_{\text{RULE}}\left(\eta\right) = 1 / p_{\text{adj}}(\eta)\times 1 / n_{j\cdot\text{adj}}(\eta)$.

Once again, the original tree features a node $\eta$ that was selected to be grown. The proposal tree differs with two child nodes denoted $\eta_L$ and $\eta_R$. We can now form the ratio:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)} &=& \frac{\left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_L\right)\right)^{g(\eta_L)} \left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_R\right)\right)^{g(\eta_R)} \mathbb{P}_{\text{SPLIT}}\left(\eta\right) \mathbb{P}_{\text{RULE}}\left(\eta\right)}{\left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta\right)\right)}\\
&=& \frac{\left(1 - \dfrac{\alpha}{\left(2 + d_{\eta}\right)^{\beta}}\right)^{g(\eta_L) + g(\eta_R)} \dfrac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}} \dfrac{1}{p_{\text{adj}}(\eta)}\dfrac{1}{n_{j\cdot\text{adj}}(\eta)}}{1 -\frac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}},
\end{aligned}$$

using that the grown node $\eta$ is growable and that the depth of the grown nodes is the depth of the parent node incremented by one ($d_{\eta_L} = d_{\eta_R} = d_{\eta} + 1$). When both child nodes are growable, some algebra gives the closed form

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)} &=& \alpha \frac{\left(1 - \frac{\alpha}{\left(2 + d_\eta\right)^{\beta}}\right)^2}{\left(\left(1+d_\eta\right)^{\beta} - \alpha\right) p_{\text{adj}}(\eta)n_{j\cdot\text{adj}}(\eta)}.
\end{aligned}$$

Versions before 1.4.5 used $b$, the number of all terminal nodes, in the transition ratio (and $b - 1$ in the prune step below), omitted $\mathbb{P}\left(\text{PRUNE}\right) / \mathbb{P}\left(\text{GROW}\right)$ (which matters at a single root node and when the two probabilities differ), and gave every terminal node the factor $1 - \mathbb{P}_{\text{SPLIT}}\left(\eta\right)$, also one that cannot be split, using the closed form above for every grow step. That sampler targeted a slightly different distribution over trees; the difference matters most when trees have terminal nodes that cannot be split, e.g., with one observation.

## Prune Proposal

A prune proposal is the "opposite" of a grow proposal. Prune selects a singly internal node (a node whose children are both terminal) and removes both of its children. Thus, each ratio will be approximately the inverse of the ratios found in the previous section concerning the grow proposal. Note also that prune steps are not considered in trees that consist of a single root node.

### Transition Ratio

We begin with transitioning from the original tree to the proposal tree:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) = \mathbb{P}\left(\text{PRUNE}\right) \mathbb{P}\left(\text{selecting $\eta$ to prune from}\right) =  \mathbb{P}\left(\text{PRUNE}\right)\frac{1}{w_2},
\end{aligned}$$

where $w_2$ denotes the number of singly internal parent nodes which have two terminal children (thus no grandchildren). To transition in the opposite direction, we are obligated to grow from node $\eta$. This is similar to Equation (9) with the growable terminal nodes of the pruned tree: those of the original tree less the child nodes of $\eta$ that are growable, plus $\eta$ itself, which is growable since it has a valid split rule, i.e., $|\mathcal{G}(\mathcal{T}_{*})| = |\mathcal{G}(\mathcal{T}_{})| - g(\eta_L) - g(\eta_R) + 1$:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right) &=&  \mathbb{P}\left(\text{GROW}\right) \frac{1}{|\mathcal{G}(\mathcal{T}_{*})|} \frac{1}{p_{\text{adj}}(\eta^*)} \frac{1}{n_{j^*\cdot\text{adj}}(\eta^*)},
\end{aligned}$$

where $\mathbb{P}\left(\text{GROW}\right) = 1$ if the pruned tree $\mathcal{T}_{*}$ is a single root node. Thus, the transition ratio is:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{\mathbb{P}\left(\text{GROW}\right)}{\mathbb{P}\left(\text{PRUNE}\right)} \frac{w_2 }{|\mathcal{G}(\mathcal{T}_{*})| p_{\text{adj}}(\eta^*)n_{j^*\cdot\text{adj}}(\eta^*)}.
\end{aligned}$$

### Likelihood Ratio

This is simply the inverse of the likelihood ratio for the grow proposal:

$$\begin{aligned}
\frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)} &=&  \sqrt{\frac{\left(\sigma^2+ n_{\ell_L} \sigma^2_\mu\right)\left(\sigma^2+ n_{\ell_R} \sigma^2_\mu\right)}{\sigma^2\left(\sigma^2+ n_\ell \sigma^2_\mu\right)}} \times \\
&& \text{exp}\left(\frac{\sigma^2_\mu}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{\ell_{~}}} R_{\ell, i}\right)^2}{\sigma^2+ n_\ell \sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell_L}} R_{\ell_L, i}\right)^2}{\sigma^2+ n_{\ell_L}\sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell_R}} R_{\ell_R, i}\right)^2}{\sigma^2+ n_{\ell_R}\sigma^2_\mu}\right)\right). \\
\end{aligned}$$

### Tree Structure Ratio

This is also simply the inverse of the tree structure ratio for the grow proposal, with $\eta_L$ and $\eta_R$ the child nodes that are pruned:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)}  &=& \frac{1 -\frac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}}{\left(1 - \dfrac{\alpha}{\left(2 + d_{\eta}\right)^{\beta}}\right)^{g(\eta_L) + g(\eta_R)} \dfrac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}} p_{\text{adj}}(\eta^*)n_{j^*\cdot\text{adj}}(\eta^*),
\end{aligned}$$

which is $\left(\left(1+d_\eta\right)^{\beta} - \alpha\right) p_{\text{adj}}(\eta^*)n_{j^*\cdot\text{adj}}(\eta^*)/ \alpha\left(1 - \alpha / \left(2 + d_\eta\right)^{\beta}\right)^2$ when both child nodes are growable.

## Change Proposal

A change proposal involves picking an internal node and changing its rule by picking both a new available predictor to split on and a new valid split value among values of the selected predictor. Although this could be implemented for use in any internal node in the tree, for simplicity we limit our implementation to singly internal nodes: those that have two terminal child nodes. (In **bartMachine** $\geq 2.0$, `changeanynode = TRUE` lifts this limit; see the end of this section.)

### Transition Ratio

The transition to a proposal tree is below:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) &=& \mathbb{P}\left(\text{CHANGE}\right) \mathbb{P}\left(\text{selecting node $\eta$ to change}\right) \times \\
&& \mathbb{P}\left(\text{selecting the new attribute to split on}\right) \times \\
&& \mathbb{P}\left(\text{selecting the new value to split on}\right).
\end{aligned}$$

When calculating the ratio, the first three terms are shared in both numerator and denominator. The probability of selecting the new value to split on will differ as different split features have different numbers of unique values available. Thus we are left with

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{n_{j^*\cdot\text{adj}}(\eta^*)}{n_{j\cdot\text{adj}}(\eta)},
\end{aligned}$$

where $n_{j^*\cdot\text{adj}}(\eta^*)$ is the number of split values available under the proposal tree's splitting rule and $n_{j\cdot\text{adj}}(\eta)$ is the number of split values available under the original tree's splitting rule.

### Likelihood Ratio

The proposal tree differs from the original tree only in the two child nodes of the selected change node. These two terminal nodes have the unexplained responses apportioned differently. Denote $R_{1\cdot}$ as the residuals of the first child node and $R_{2\cdot}$ as the unexplained responses in the second child node. Thus we begin with:

$$\begin{aligned}
\frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)} &=& \frac{\mathbb{P}\left(R_{1^*,1}, \ldots, R_{1^*, n_{1^*}}~|~\sigma^2\right)\mathbb{P}\left(R_{2^*,1}, \ldots, R_{2^*, n_{2^*}}~|~\sigma^2\right)}{\mathbb{P}\left(R_{1,1}, \ldots, R_{1, n_{1}}~|~\sigma^2\right)\mathbb{P}\left(R_{2,1}, \ldots, R_{2, n_{2}}~|~\sigma^2\right)},
\end{aligned}$$

where the responses denoted with an asterisk are the responses in the proposal tree's child nodes.

Substituting Equation (10) four times and using some algebra, the following expression is obtained for the ratio:

$$\begin{aligned}
&& \sqrt{\frac{\left(\frac{\sigma^2}{\sigma^2_\mu} + n_1\right) \left(\frac{\sigma^2}{\sigma^2_\mu} + n_2\right)}{\left(\frac{\sigma^2}{\sigma^2_\mu} + n_1^*\right) \left(\frac{\sigma^2}{\sigma^2_\mu} + n_2^*\right)}} \times \\
&&  \text{exp}\left(\frac{1}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{1^*}} R_{1^*, i}\right)^2}{n_{1^*}+ \frac{\sigma^2}{\sigma^2_\mu}} + \frac{\left(\sum_{i=1}^{n_{2^*}} R_{2^*, i}\right)^2}{n_{2^*}+ \frac{\sigma^2}{\sigma^2_\mu}} - \frac{\left(\sum_{i=1}^{n_{1}} R_{1, i}\right)^2}{n_{1}+ \frac{\sigma^2}{\sigma^2_\mu}} - \frac{\left(\sum_{i=1}^{n_{2}} R_{2, i}\right)^2}{n_{2}+ \frac{\sigma^2}{\sigma^2_\mu}}\right)\right),
\end{aligned}$$

which simplifies to

$$\begin{aligned}
\text{exp}\left(\frac{1}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{1^*}} R_{1^*, i}\right)^2 - \left(\sum_{i=1}^{n_{1^*}} R_{1, i}\right)^2}{n_{1}+ \frac{\sigma^2}{\sigma^2_\mu}} + \frac{\left(\sum_{i=1}^{n_{1^*}} R_{2^*, i}\right)^2 - \left(\sum_{i=1}^{n_{1^*}} R_{2, i}\right)^2}{n_{2}+ \frac{\sigma^2}{\sigma^2_\mu}}\right)\right),
\end{aligned}$$

if the number of responses in the children do not change in the proposal ($n_1 = n_1^*$ and $n_2 = n_2^*$).

### Tree Structure Ratio

The proposal tree has the same structure as the original tree. Thus we only need to take into account the changed node's children:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)} = \frac{\left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_{1^*}\right)\right)^{g(\eta_{1^*})} \left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_{2^*}\right)\right)^{g(\eta_{2^*})} \mathbb{P}_{\text{SPLIT}}\left(\eta_*\right) \mathbb{P}_{\text{RULE}}\left(\eta_*\right)}{\left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_1\right)\right)^{g(\eta_1)} \left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_2\right)\right)^{g(\eta_2)} \mathbb{P}_{\text{SPLIT}}\left(\eta\right) \mathbb{P}_{\text{RULE}}\left(\eta\right)}.
\end{aligned}$$

The probability of splits remains the same because the child nodes are at the same depths ($d_\eta + 1$). The probability of selecting the new value to split on will differ as different split features have different numbers of unique values available, and the new rule can change whether a child node is growable. We are left with

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)} = \frac{n_{j\cdot\text{adj}}(\eta)}{n_{j^*\cdot\text{adj}}(\eta^*)} \left(1 - \frac{\alpha}{\left(2 + d_\eta\right)^{\beta}}\right)^{g(\eta_{1^*}) + g(\eta_{2^*}) - g(\eta_1) - g(\eta_2)}.
\end{aligned}$$

The first factor is the inverse of the transition ratio. Hence, for the change step, the Metropolis-Hastings ratio $r$ is the likelihood ratio times the second factor, which is 1 unless the change makes a child node growable or not growable (versions before 1.4.5 used the likelihood ratio alone).

### Changing Any Internal Node

With `changeanynode = TRUE` the node is picked among all internal nodes. Its new rule sends other observations to the two sides, so the split values that are available to the nodes below it change as well, and their rules must be carried over to their new observations. For the observations that a node had, every split value from its own up to just below the next larger value gives the same rule. We draw a value $u$ uniformly among the $g$ training values of the predictor in that stretch, and give the node the largest value of its new observations that is at most $u$. The reverse proposal with the same $u$ restores the old rule, because $u$ also lies in the corresponding stretch of the new one, which has $g^*$ training values. Each node carried over thus contributes the factor $g / g^*$ to the transition ratio. If one of them cannot be given a rule, the proposal is rejected. The likelihood and tree structure ratios are products over the whole subtree. On eight data sets this proposal made no difference with ten to 100 predictors; with 1,000 predictors and more change proposals (`mhprobsteps = c(0.15, 0.15, 0.7)`) it lowered the RMSE by about 4%. It takes up to a third more time.

## References

Albert, J H, and S Chib. 1993. "Bayesian Analysis of Binary and Polychotomous Response Data." *Journal of the American Statistical Association* 88 (422): 669--79. <https://doi.org/10.1080/01621459.1993.10476321>.

Chipman, H A, E I George, and R E McCulloch. 2010. "BART: Bayesian Additive Regressive Trees." *The Annals of Applied Statistics* 4 (1): 266--98. <https://doi.org/10.1214/09-aoas285>.

Gelman, A, J B Carlin, H S Stern, and D B Rubin. 2004. *Bayesian Data Analysis*. 2nd ed. Chapman & Hall / CRC.

Geman, S, and D Geman. 1984. "Stochastic Relaxation, Gibbs Distributions, and the Bayesian Restoration of Images." *IEEE Transaction on Pattern Analysis and Machine Intelligence* 6: 721--41. <https://doi.org/10.1109/tpami.1984.4767596>.

Hastie, T, and R Tibshirani. 2000. "Bayesian Backfitting." *Statistical Science* 15 (3): 196--213. <https://doi.org/10.1214/ss/1009212815>.

Hastings, W K. 1970. "Monte Carlo Sampling Methods Using Markov Chains and Their Applications." *Biometrika* 57 (1): 97--109. <https://doi.org/10.2307/2334940>.

Kindo, B P, H Wang, and E A Peña. 2016. "Multinomial Probit Bayesian Additive Regression Trees." *Stat* 5 (1): 119--31. <https://doi.org/10.1002/sta4.110>.

Linero, A R. 2018. "Bayesian Regression Trees for High-Dimensional Prediction and Variable Selection." *Journal of the American Statistical Association* 113 (522): 626--36. <https://doi.org/10.1080/01621459.2016.1264957>.

Pratola, M T, H A Chipman, D Higdon, R E McCulloch, and W Rust. 2013. "Parallel Bayesian Additive Regression Trees." University of Chicago.

[^1]: In the original formulation, Chipman, George, and McCulloch (2010) include an additional alteration called SWAP. Due to the complexity of the bookkeeping associated with this alteration, we do not implement it.
<!-- end theory appendix -->
