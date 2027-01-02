# The vignette: bartMachine in Java
<!-- Generated from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit the source, not this file. -->

This is the counterpart in Java of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression Trees*
(Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought up to
date with version 2.4.0). Please cite that article. It has the same sections, data, settings and seeds, with the code, outputs and figures of the
package `io.github.kapelner:bartmachine`.

Every block of code below is run by `docs/run_vignette.py`, with the versions in [TESTED.md](../TESTED.md). The output under a block is what it
printed, and the script compares every number of the blocks marked for it with the same number printed by R's vignette
(`bindings/vignette/r_outputs.txt` in the repository), to the digits that R prints: the engine is the same, so the numbers are the same.

Where the package has no counterpart of an R function, this page says so; where a few lines of Java make one, they are shown. Only what needs R itself
is left out: how R's package is installed, and the R packages bartMan and bartXViz.

# Introduction

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. BART has done well in many simulations and applications, such as
predicting avalanches on mountain roads (Blattenberger and Fowles 2014), how transcription factors interact with DNA (Zhou and Liu 2008) and the
revenues of movies (Eliashberg, Hui and Zhang 2010). bartMachine was written for R; its engine is in C++, and this package calls the same engine from
Java through the Foreign Function and Memory API. Models are built, and everything computed from them, by the same code as in R: a model with a seed
and a number of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and prediction intervals,
plots for checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014),
informed priors on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).

bartMachine is a fast, easy-to-use machine learning package, rich in plots. It uses as many cores as desired: models are built in parallel, and so are
predictions, cross-validation, variable selection and many other features.

The engine does not depend on any language, and since version 2.3.0 it has a package in fourteen of them, with a C interface for any other. Every
package gives the same models for the same data, settings and seed, and all of them read and write the same model file, so a model fitted in one
language can be used in any other (see *Other languages*). The table lists the registry where each package is or will be published. Until then, each
is installed from its folder of the repository <https://github.com/kapelner/bartMachine>, named after its language. Each package has this vignette on
the website, <https://kapelner.github.io/bartMachine/>.

| Language | Package | Registry |
|---|---|---|
| [R](https://kapelner.github.io/bartMachine/) | `bartMachine` | CRAN |
| [Python](https://kapelner.github.io/bartMachine/python/) | `bartmachine` | PyPI |
| [JavaScript](https://kapelner.github.io/bartMachine/javascript/) | `bartmachine` | npm |
| [MATLAB, Octave](https://kapelner.github.io/bartMachine/matlab/) | `bartmachine` | MATLAB File Exchange, Octave Packages |
| [Julia](https://kapelner.github.io/bartMachine/julia/) | `BartMachine` | the General registry |
| [Java](https://kapelner.github.io/bartMachine/java/) | `io.github.kapelner:bartmachine` | Maven Central |
| [Ruby](https://kapelner.github.io/bartMachine/ruby/) | `bartmachine` | RubyGems.org |
| [C#](https://kapelner.github.io/bartMachine/csharp/) | `BartMachine` | NuGet |
| [Rust](https://kapelner.github.io/bartMachine/rust/) | `bartmachine` | crates.io |
| [Go](https://kapelner.github.io/bartMachine/go/) | `github.com/kapelner/bartMachine/go/v2` | the Go module proxy |
| [PHP](https://kapelner.github.io/bartMachine/php/) | `kapelner/bartmachine` | Packagist |
| [Stata](https://kapelner.github.io/bartMachine/stata/) | `bartmachine` | GitHub (`net install`), SSC later |
| [Erlang, Elixir](https://kapelner.github.io/bartMachine/erlang/) | `bartmachine` | Hex |
| [Swift](https://kapelner.github.io/bartMachine/swift/) | `BartMachine` | the Swift Package Index |

Building models is parallel (the Gibbs chains run on several threads), and so are prediction, cross-validation, the permutation tests and variable
selection.

**Installing.** Java 22 or later. With Maven:

```xml
<dependency>
  <groupId>io.github.kapelner</groupId>
  <artifactId>bartmachine</artifactId>
  <version>2.4.0</version>
</dependency>
```

The jar holds the engine for Linux, macOS and Windows. Start Java with `--enable-native-access=ALL-UNNAMED`. The [guide](guide.md) is a shorter
introduction; this vignette is the long one.


The original article (Kapelner and Bleich 2016) has been cited by about 400 works. Those that used the R package applied it, for instance, to choosing
between psychotherapies for depression (Cohen et al. 2020), dosing warfarin (Steiner et al. 2021), predicting childhood asthma (Ahmadiankalati et al.
2024), gait analysis in children with cerebral palsy (Schwartz et al. 2024), forecasting peak electricity load (Chen et al. 2016), the reliability of
power grids (Dehghani, Zamanian and Shafieezadeh 2021), energy savings in buildings (Touzani et al. 2019), the recovery of forests after fire (Sun et
al. 2021), measuring soil carbon (Goodwin et al. 2022), non-response in surveys (Küfner, Sakshaug and Zins 2022), the success of crowdfunding
campaigns (Blanchard et al. 2023), the effects of contact between ethnic groups (Asimovic, Ditlmann and Samii 2024) and the arrival time of solar
storms (Chen et al. 2025).

*Changes since the original publication* summarizes what is new since then. *Overview of BART* introduces the model, and *How bartMachine works* its
speed, its handling of missing data and its method of variable selection. *Fitting and checking a regression model* fits a model step by step and
checks its assumptions and convergence, and *Understanding a model* explores what the model has learned. *Missing data and variable selection* fits
data with missing values and selects variables, *Priors and interactions* shapes the prior and finds interactions, *Extensions of the model* extends
the model, and *Saving and reproducing* saves and reproduces models. *Features for classification* turns to classification, and *Models built on the
fits* to causal effects, survival, competing risks, recurrent events and responses with many zeros. *Calibration and other packages* introduces other
BART packages and summarizes a study that compares them, and *Interoperability* shows how models move between the languages and how AI assistants can
use the package. We conclude, with our plans, in the *Discussion*.

## Changes since the original publication

The original article describes version 1.2.1 of the R package, whose engine was written in Java. This is what has changed since. The package for Java
came with version 2.3.0 and has all of it; the file `NEWS.md` of the R package has the full record.

- **A new engine.** Since version 2.0 the engine is written in C++, and needs no other software. Since version 2.1.0 all computation is done in the
  engine, which is why it could be given to other languages. The model is the same: before its random number generator was replaced, the new engine
  reproduced the trees of the old one exactly, on 32 models that cover all settings. The license is MIT.
- **Speed.** The engine has been rewritten for speed and memory (see *Speed improvements and parallelization*); in version 2.2.0 a fit takes half to
  four fifths of the time of version 2.1.0. Every function that builds many models (cross-validation, the permutation tests, variable selection, and
  the averages over replicates) builds them in parallel.
- **Corrected tests.** Version 2.1.0 corrected the omnibus test of all covariates for regression and the linearity test, which had rejected always in
  versions 1.4.2 to 2.0.0, the tests of several covariates, which are now permuted as a unit, the covariate tests for classification, the counts and
  standard errors of the interactions, and, for data with factors, which predictors the interaction constraints apply to.
- **Several chains and convergence diagnostics.** The number of chains does not have to equal the number of cores, and chains can start from trees
  drawn from the prior. The diagnostics report the split $\hat{R}$, the bulk and tail effective sample sizes (Vehtari et al. 2021) and Geweke's (1992)
  $z$-scores, and the summary of a model shows its $\hat{R}$ (see *Multiple chains*).
- **Building in the background.** A build can return at once while the chains run; the model can be followed, stopped early and then used (see
  *Building in the background*). New in version 2.4.0.
- **Reproducibility.** A seed makes a model reproducible on any number of cores and every platform, and also everything that is computed with it, such
  as the folds of cross-validation and the permutations of the tests (see *Reproducibility*).
- **Interaction constraints** restrict which predictors may interact, along the whole path from the root of a tree to a leaf (see *Interaction
  constraints*).
- **New priors and starts.** Since version 2.2.0 the sparse prior learns which predictors to split on (see *Informed prior information on
  covariates*), and $k$ can be drawn along with the trees (see *Model building*); since version 2.3.0 both are defaults, the latter for classification
  with two classes only. Off by default: chains that start from good trees, and splits that separate sets of levels of a factor. Turn both off for the
  models of version 2.2.0.
- **Cross-validation.** The hyperparameters can be searched over ranges instead of trying every point of a grid, and covariate tests can stop early.
  For classification, they are chosen by the out-of-fold Brier score by default, with a new default grid for $k$. The tree prior's $\alpha$ can be
  cross-validated too. Since version 2.4.0 a drawn $k$ can be compared with fixed ones, models with the sparse prior with models without it, and a
  constant with a varying noise variance, and a regression can be judged by the log predictive density.
- **Sampler options.** Chains can be thinned (see *Multiple chains*), and split values can be drawn from an evenly spaced grid (see *Split values from
  a grid*). The change proposal can alter any split of a tree (see *Sampling to Modify Tree Structure*).
- **Saving models.** Since version 2.3.0 a model is saved to a file, a fraction of the former size, that every language reads (see *Model persistence
  across sessions and languages*).
- **Tree proposals.** Version 1.4.5 corrected the Metropolis-Hastings ratios of the grow and prune steps and the tree prior: the grow step's leaf
  count is now the number of terminal nodes it can split, the probability of proposing a grow at a single root node is 1, and a terminal node that
  cannot be split has prior split probability zero. On a small problem whose posterior over trees can be enumerated, the total variation distance
  between the sampler's draws and the posterior fell from 0.18 to 0.004, and in an exact simulation-based calibration the share of extreme ranks of
  $f(\mathbf{x})$ moved from 0.193 to 0.199 (0.200 expected), removing a small excess spread of the posterior draws.
- **New models (2.3.0; in this package with 2.4.0 at the latest).** More than two classes; models built on the fits for causal effects, survival,
  competing risks, recurrent events and responses with many zeros; a linear part and random intercepts, censored and ordinal responses,
  heteroskedastic BART, Bayesian causal forests, quantiles, errors of any shape and counts.
- **Other languages (2.3.0).** Packages for thirteen languages besides R on the same engine, which read and write the same model file (see *Other
  languages*).
- **Checks of the predictions (2.4.0).** Calibration, simulated against observed responses, regions of systematic error and extrapolation (see
  *Checking the predictions*), the assumptions behind a causal effect (see *Causal effects*) and survival predictions (see *Survival times*).
- **Priors (2.4.0).** The standard deviation of random intercepts has a half-Cauchy prior, which changes the results of all models with them (see *A
  linear part and random intercepts*). `variancePriorSd` sets how much the noise of a heteroskedastic model may vary a priori. The model of a causal
  effect can keep the treatment out of the sparse prior (`sparseCovariatesOnly`, see *Causal effects*).
- **Sampling error (2.4.0).** The summary of a model shows how far the mean prediction is still off because the draws are finite, if there are two
  chains or more (see *Model building*).
- **Exact prediction intervals.** Since version 2.2.0 they are the quantiles of the posterior predictive distribution instead of those of a simulation
  from it (see *Credible intervals and prediction intervals*).

<!-- theory part 1 -->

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

<!-- end theory part 1 -->

# How bartMachine works

The package divides its work among threads at the level of the chains, the predictions and the models of the functions that build many. A model holds
the entire posterior distribution of the tree ensembles, so predictions and everything else about the trees need no new run of the Gibbs sampler, and
it can be saved (see *Model persistence across sessions and languages*). *Calibration and other packages* reports its predictive accuracy on many data
sets.

## Speed improvements and parallelization

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options decide this:

- `numChains`, the number of chains, a setting of the model in `BartOptions`. Each runs its own burn-in of `numBurnIn` iterations and then draws
  `numSamples / numChains` (rounded up) posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is
  a chain per core unless `num_chains` is set.
- `RunOptions.threads(n)`, the number of threads of the engine, given to each call (by default the number of processors). It does not change any
  result: with a `seed` and `numChains`, a model is the same for every number of threads and on every machine.

A machine that runs several programs with bartMachine at once should give each of them a thread or two. The in-sample statistics that R's
`bartMachine()` computes while it builds the model are computed here by predicting the training data, which gives the same numbers.

With the default 250 burn-in iterations, 1,000 posterior samples and four chains, each chain draws 500 samples: 250 for its burn-in and 250 that are
kept. This has the drawback that the burn-in is repeated in every chain (which suffers from Amdahl's law), but the chains are independent, so their
pooled samples are less correlated, which may predict better. Prediction and the other features scale with the number of cores without such
diminishing returns.

The threads are provided by OpenMP (Dagum and Menon 1998), the standard interface for shared-memory parallelism in C++. Work is split into independent
units: a Gibbs chain when models are built, and a block of records for predictions and intervals. Each thread takes the next unit as soon as it has
finished one, so the cores stay busy even if some units take longer than others. A function that builds many models puts the chains of all of them in
one such queue. All threads read the same copy of the training data, and each chain has its own random number generator, so the results do not depend
on which thread does what. The threads work in slices of about 0.1 seconds, between which the engine checks whether the user has asked to stop. If the
engine was compiled without OpenMP, everything runs on one core with the same results.

A number of computational shortcuts make the sampler fast:

- The unfitted responses of each tree (Equation (4) of *Overview of BART*) need not be computed from all trees: a running vector is updated as the
  Gibbs sampler goes from tree to tree, and the residuals for the draw of $\sigma^2$ come from it too.
- The likelihood ratios are functions of the squared sums of the responses only, and do not need the sum of the squares (see *Sampling to Modify Tree
  Structure*).
- A tree proposal is made on the tree itself and undone if rejected, instead of on a copy. Candidate split values are found from ranks computed once
  per model. The running vectors are updated for one tree and prepared for the next in a single pass over the data, for which each tree stores the
  leaf of every observation in two bytes.
- The inner loops use the vector instructions of the processor, chosen when the program runs, in a way that gives the same results on every processor.
  The engine has its own exponential and logarithm, so that a model with a given seed has the same numbers on every platform.
- The roots of all trees share one list of the records. Folds of cross-validation and permuted predictors derive their ranks from those of the data
  instead of sorting again, and a permutation copies only the columns it permutes. Whether a proposed leaf could be split further is settled by a few
  of its records instead of their list, which makes fits for data with ties (integers, rounded values and the dummies of factors) about twice as fast.
- Prediction passes blocks of 64 records down a tree at a time. Most trees keep their splits from one posterior sample to the next; their records are
  not routed again, and for the posterior mean of a regression model such a run of trees is replaced by one tree with averaged leaf values, so that
  the predictions take a third of the time or less.

With these, a fit of version 2.2.0 takes 0.58 to 0.79 of the time of version 2.1.0 on one core, and 0.12 to 0.47 for data with ties. R keeps the data
of a prediction in memory for the next call, which its option `keep_in_memory` controls; here nothing of the data is kept between predictions, so
there is no such option.

The in-sample statistics of a model are its predictions of the training data $\hat{y}$, the residuals $e = y - \hat{y}$, the $L_1$ error $\sum |e_i|$,
the $L_2$ error $\sum e_i^2$, the pseudo-$R^2$, which is $1 - L_2 / \sum (y_i - \bar{y})^2$, and the root mean squared error $\sqrt{L_2 / n}$.

The two figures show the time to build a model by the number of records $n$, for a linear regression with 20 normal covariates and $m = 50$ trees. The
timings are those of the original article, for version 1.2.1 in Java on a computer with four cores, and are kept for the record; current versions are
considerably faster. The engine no longer needs the options of that version that they compare (`mem_cache_for_speed` and `run_in_sample`).

![Time to build a model, large samples](https://raw.githubusercontent.com/kapelner/bartMachine/master/R/vignettes/speed_full4.png)

![Time to build a model, small samples](https://raw.githubusercontent.com/kapelner/bartMachine/master/R/vignettes/speed_zoomed4.png)

The time is approximately linear in $n$, and largely unaffected by the number of predictors (Chipman, George and McCulloch 2010). In version 1.2.1
four cores instead of one saved about 30% of it, and leaving out the in-sample statistics about half.

## Missing data in bartMachine

The engine incorporates missing data natively into both model building and prediction (Kapelner and Bleich 2015). Of the ways to do so in tree-based
methods (reviewed by Ding and Simonoff 2010) it uses "Missing Incorporated in Attributes" (MIA; Twala, Jones and Hand 2008), which extends the
splitting rules to (a) also send the missing values to the left or to the right and (b) use missingness itself as a variable to split on. For a
predictor $j$ and a split value $x^*_{ij}$ the rules are:

- If $x_{ij}$ is missing, send it to the left; if it is present and $x_{ij} \le x^*_{ij}$, send it to the left, otherwise to the right.
- If $x_{ij}$ is missing, send it to the right; if it is present and $x_{ij} \le x^*_{ij}$, send it to the left, otherwise to the right.
- If $x_{ij}$ is missing, send it to the left; if it is present, send it to the right.

These rules are drawn uniformly during the grow and change steps. To split on missingness itself, dummy vectors of length $n$ are made for the $p$
attributes, $M_1, \ldots, M_p$, which are 1 where the entry is missing and 0 where it is present. The training matrix is augmented with them, which
can increase the number of predictors by up to a factor of 2; but BART's run time increases only negligibly in the number of covariates (Chipman,
George and McCulloch 2010, Section 6), which has been our experience with the augmented matrix too. *Incorporating missing data* below builds such a
model.

## Variable selection by permutation

The variable selection of Bleich et al. (2014) suits problems where few of many covariates influence the response. It uses the *variable inclusion
proportions*: the proportion of times each predictor is chosen for a splitting rule among all splitting rules of the model (see *Variable
importance*). First the model's proportions are computed. Then the response is permuted, which breaks its relationship with the covariates, and the
model is built again; its proportions are "null" ones. Repeated many times, this gives a null distribution. Three rules, in the order of their
stringency, select from it:

- **Local**: select a predictor if its proportion exceeds the $1 - \alpha$ quantile of its own null distribution, the observed proportion counted as
  one of its values.
- **Global SE**: select it if its proportion exceeds a threshold from the mean and the standard deviation of its own null distribution with a
  multiplier shared by all predictors. (Since version 2.2.0 the multiplier comes from null proportions that are standardized as the observed ones are,
  by all other values, so that this rule too selects any useless predictor with probability at most $\alpha$.)
- **Global Max**: select it if its proportion exceeds the $1 - \alpha$ quantile of the maximum of the null proportions over all predictors, the
  observed proportion again counted as one of its values.

With $B$ permutations, the local and the global max rule select a proportion if at most $\alpha(B + 1) - 1$ of the null values are at least as large,
e.g., 4 of 100 for $\alpha = 0.05$. At least $1/\alpha - 1$ permutations are therefore needed to select anything, 19 for $\alpha = 0.05$. Bleich et
al. (2014) and versions before 2.1.0 use the quantile of the null values alone, which can select a useless predictor slightly more often than $\alpha$
(Phipson and Smyth 2010).

The global SE rule is a compromise, but behaves more similarly to the global max rule. The best rule depends on how sparse the problem is, which is
often unknown, so cross-validation can choose it. That performs favorably compared to variable selection by the "importance scores" of random forests,
which rely on the loss of out-of-bag accuracy when the values of a predictor are shuffled (Bleich et al. 2014). *Selecting variables* below shows all
of this.

# Fitting and checking a regression model

We illustrate the package with real and simulated data, first for regression.

## Computing parameters

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
`numChains(4)` where R leaves it to the number of cores, and the seeds that R gives. The models whose summary is printed, and those whose predictions
are checked with models of folds, instead have a chain per thread on four threads (`run`), which is the same model, as R's summary mentions the chains
only when they were set, and the models of the folds have one chain only when they were not.

The first block sets the number of threads and defines two small helpers used below: `Frame`, a data frame read from the CSV files of
`bindings/vignette/data`, and `Report`, which prints a model the way R's `print()` does.

```java
RunOptions run = RunOptions.threads(Integer.parseInt(System.getenv().getOrDefault("BARTMACHINE_THREADS", "4")));
Path data = Path.of("../../bindings/vignette/data");   // in the repository
Path figures = Files.createDirectories(Path.of("vignette-figures"));
```

<!-- helper -->
```java
/** Columns read from a CSV file: a column is numeric if all its values are numbers, else a factor; an empty field is a missing value. */
record Frame(List<String> names, List<String[]> values) {
    static Frame read(Path file) throws IOException {
        List<String> lines = Files.readAllLines(file);
        List<String> names = Arrays.stream(lines.get(0).split(",")).map(s -> s.replace("\"", "")).toList();
        List<String[]> values = new ArrayList<>();
        for (int j = 0; j < names.size(); j++) {
            values.add(new String[lines.size() - 1]);
        }
        for (int i = 1; i < lines.size(); i++) {
            String[] fields = lines.get(i).split(",", -1);
            for (int j = 0; j < fields.length; j++) {
                values.get(j)[i - 1] = fields[j].isEmpty() ? null : fields[j].replace("\"", "");
            }
        }
        return new Frame(names, values);
    }
    int rows() { return values.get(0).length; }
    boolean isNumeric(int j) { return Arrays.stream(values.get(j)).allMatch(v -> v == null || v.matches("-?[0-9.]+(e-?[0-9]+)?")); }
    double[] numbers(String name) {
        return Arrays.stream(values.get(names.indexOf(name))).mapToDouble(v -> v == null ? Double.NaN : Double.parseDouble(v)).toArray();
    }
    String[] texts(String name) { return values.get(names.indexOf(name)); }
    Frame without(String... drop) {
        List<String> n = new ArrayList<>();
        List<String[]> v = new ArrayList<>();
        for (int j = 0; j < names.size(); j++) {
            if (!Arrays.asList(drop).contains(names.get(j))) {
                n.add(names.get(j));
                v.add(values.get(j));
            }
        }
        return new Frame(n, v);
    }
    /** The rows given, counted from 0 */
    Frame rows(int... rows) {
        return new Frame(names, values.stream().map(v -> Arrays.stream(rows).mapToObj(i -> v[i]).toArray(String[]::new)).toList());
    }
    Frame rows(int from, int to) { return rows(IntStream.range(from, to).toArray()); }
    /** R's na.omit() */
    Frame completeRows() {
        return rows(IntStream.range(0, rows()).filter(i -> values.stream().allMatch(v -> v[i] != null)).toArray());
    }
    /** The same rows with these columns missing */
    Frame withMissing(String... columns) {
        List<String[]> v = new ArrayList<>(values);
        for (String c : columns) {
            v.set(names.indexOf(c), new String[rows()]);
        }
        return new Frame(names, v);
    }
    /** The table for the engine; the levels of a factor are those that occur, as after R's na.omit() and droplevels() */
    DataTable table() {
        DataTable.Builder b = DataTable.builder();
        for (int j = 0; j < names.size(); j++) {
            if (isNumeric(j)) {
                b.numbers(names.get(j), numbers(names.get(j)));
            } else {
                b.factor(names.get(j), values.get(j));
            }
        }
        return b.build();
    }
}

/** R's numbers, printed as R prints them. */
class Report {
    static String round(double x, int digits) {
        return new java.math.BigDecimal(x).setScale(digits, java.math.RoundingMode.HALF_EVEN).stripTrailingZeros().toPlainString();
    }
    static String signif(double x, int digits) {
        return new java.math.BigDecimal(x).round(new java.math.MathContext(digits)).stripTrailingZeros().toPlainString();
    }
    static double[] residuals(BartModel model, DataTable x, double[] y) {
        double[] yHat = model.predict(x);
        return IntStream.range(0, y.length).mapToDouble(i -> y[i] - yHat[i]).toArray();
    }
    /** L1, L2, RMSE and pseudo-R^2 of predictions, computed by the engine as R computes them */
    static double[] errors(double[] y, double[] yHat) {
        RegressionErrors e = Bart.regressionErrors(y, yHat);
        return new double[] {e.l1(), e.l2(), e.rmse(), e.pseudoRsq()};
    }
    /**
     * R's confusion matrix: rows the actual classes, columns the predicted ones, with the shares of errors. The counts come from the engine, as R's:
     * levels.get(0) is the class whose probability is given, predicted where it is above probRuleClass.
     */
    static void confusion(String[] actual, double[] probability, double probRuleClass, List<String> levels) {
        double[] isFirst = Arrays.stream(actual).mapToDouble(v -> v.equals(levels.get(0)) ? 1 : 0).toArray();
        ClassificationErrors errors = Bart.classificationErrors(isFirst, probability, probRuleClass);
        int[][] n = errors.counts();
        String a = levels.get(0), b = levels.get(1);
        System.out.printf("%-10s %12s %13s %12s%n", "", "predicted " + a, "predicted " + b, "model errors");
        for (int i = 0; i < 2; i++) {
            System.out.printf("%-10s %12.3f %13.3f %12.3f%n", "actual " + levels.get(i), (double) n[i][0], (double) n[i][1],
                    (double) n[i][1 - i] / (n[i][0] + n[i][1]));
        }
        System.out.printf("%-10s %12.3f %13.3f %12.3f%n", "use errors", (double) n[1][0] / (n[0][0] + n[1][0]),
                (double) n[0][1] / (n[0][1] + n[1][1]), errors.misclassified());
    }
}
```

```java
System.out.println("bartMachine engine " + Bart.engineVersion());
```

```text
bartMachine engine 2.4.0
```

Every long call checks about ten times a second whether it should stop: `Thread.interrupt()` or `Future.cancel(true)` ends it with a
`BartInterruptedException`, and a progress function can stop it too. The models live in native memory; `close()` frees it at once (a model is also
freed when it is garbage collected), and `try`-with-resources does that for you. The class labels of a model and the order of the levels in
`Report.confusion` are explained in the section on classification.

The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that
every language reads the same numbers); those that R simulates were drawn there with R's random numbers, which no other language has. `Frame` reads
them: a column whose values are all numbers is numeric, the others are factors, and an empty field is a missing value.

The following sections use a dataset of $n = 201$ automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's `na.omit()` does, and separate the predictors
from the response:

```java
Frame automobile = Frame.read(data.resolve("automobile.csv")).completeRows();
double[] y = automobile.numbers("log_price");
Frame xFrame = automobile.without("log_price");
DataTable x = xFrame.table();
System.out.println(x.rows() + " rows, " + x.names().size() + " columns");
```

```text
160 rows, 24 columns
```

After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as in R.

## Model building

The default hyperparameters follow Chipman, George and McCulloch (2010): $m = 50$ trees, $\alpha = 0.95$, $\beta = 2$, $k = 2$, $q = 0.9$, $\nu = 3$,
and GROW / PRUNE / CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally
important *a priori*. A default model:

```java
BartModel bartMachine = Bart.bartMachine(x, Response.numeric(y), BartOptions.builder().seed(1).build(), run);
System.out.println(bartMachine);
```

```text
BartModel[regression, 50 trees, 1000 draws, 41 features]
```

The model is for regression because the response is `Response.numeric`. Its defaults are the engine's, read by `BartOptions.defaults()`. `summary()`
gives R's summary of a model (what R prints for `bart_machine`), line for line, made by the engine; `toString()` gives the one line above:

<!-- R: 638 -->
```java
System.out.print(bartMachine.summary());
```

```text
bartMachine v2.4.0 for regression

training data size: n = 160 and p = 41 
built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 0.014 
avg sigsq estimate after burn-in: 0.00756 
split R-hat for f(x), largest of 50 training rows: 1.401 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
sampling error of the mean prediction: 0.00075 of the variance of y (4 chains) 

in-sample statistics:
 L1 = 7.99 
 L2 = 0.64 
 rmse = 0.06 
 Pseudo-Rsq = 0.9792
p-val for shapiro-wilk test of normality of residuals: 0.03686 
p-val for zero-mean noise: 0.98717 

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

Line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to build
the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of $\sigma^2$ is based,
line 7 the model's estimate of $\sigma^2$, the average of its draws, and line 8 the largest split $\hat{R}$ of $f(x)$ at 50 training rows across the
four chains: values above 1.01 suggest that the chains have not converged to the same distribution (see *Multiple chains* below). Then come in-sample
statistics and tests of the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for
caution with what relies on the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. `Bart.kFoldCv` gives the out-of-fold predictions of $k$-fold cross-validation; R's
`k_fold_cv` adds the errors, which `Bart.regressionErrors` computes as R does. The folds are drawn from the seed, as in R. For regression, the models
of the folds have one chain each, as in R:

<!-- R: 694 -->
```java
CrossValidation tenFold = Bart.kFoldCv(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(),
        Grid.builder().k(2).build(), 10, run);
double[] oos = Report.errors(y, tenFold.predictions().column(0));
System.out.printf("L1_err %s%nL2_err %s%nrmse %s%nPseudoRsq %s%n", Report.signif(oos[0], 7), Report.signif(oos[1], 7),
        Report.signif(oos[2], 7), Report.signif(oos[3], 7));
```

```text
L1_err 15.82445
L2_err 2.639056
rmse 0.1284294
PseudoRsq 0.9147425
```

The pseudo-$R^2$ is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller). The
out-of-fold predictions are in `tenFold.predictions()`. Folds can also be given, a fold number per row, to keep related rows together or to compare
models on the same folds.

How does the number of trees $m$ change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to
5,000 and 200 random splits of the data, which takes about an hour on ten cores. The package has the same function, `Bart.rmseByNumTrees`; this page
runs it with the defaults of R's `rmse_by_num_trees()` instead (up to 200 trees, 4 replicates, 30% held out), so its figure is not that of R's
vignette:

```java
int[] numTrees = {5, 10, 20, 30, 40, 50, 100, 150, 200};
Matrix rmses = Bart.rmseByNumTrees(x, Response.numeric(y), BartOptions.builder().numChains(4).seed(1).build(), numTrees, 4, false, 0.3, run);
Plots.rmseByNumTrees(numTrees, rmses, false).savePng(figures.resolve("rmse_by_num_trees.png"), 700, 500);
```

![Out-of-sample RMSE by the number of trees](vignette-figures/rmse_by_num_trees.png)

In R's figure the error falls quickly up to about $m = 50$ and only slowly after that: with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$. `Bart.kFoldCv` takes the points of a `Grid`,
which holds every combination of the values it is given, so the pairs of $(\nu, q)$ are three grids made one by `Grid.concat`. The models of the folds
have one chain, the final model four. Points that differ only in $(\nu, q)$ share the models of their folds, whose draws are reweighted by the ratio
of the priors of $\sigma^2$, as in R; which model they share depends on the settings in the grid:

<!-- R: 780 -->
```java
Grid regressionGrid = Grid.concat(
        Grid.builder().k(2, 3, 5).nu(3).q(0.9).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(3).q(0.99).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(10).q(0.75).numTrees(50, 200).build());
CrossValidation cv = Bart.kFoldCv(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(), regressionGrid, 5, run);
BartOptions cvOptions = regressionGrid.at(cv.best(), BartOptions.builder().numChains(4).seed(1).build());
BartModel bartMachineCv = Bart.bartMachine(x, Response.numeric(y), cvOptions.toBuilder().numChains(0).build(), run);
System.out.printf("  bartMachine CV win: k: %s nu, q: %s, %s m: %d%n", Report.round(cvOptions.k().getAsDouble(), 2), Report.round(cvOptions.nu(), 2),
        Report.round(cvOptions.q(), 2), cvOptions.numTrees());
```

```text
  bartMachine CV win: k: 2 nu, q: 3, 0.99 m: 200
```

`cv.errors()` holds the out-of-fold RMSE of every point of the grid.

The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data). In sample:

```java
double[] inSample = Report.errors(y, bartMachineCv.predict(x));
System.out.printf("in sample: L1 %s, L2 %s, pseudo-R^2 %s%n", Report.round(inSample[0], 2), Report.round(inSample[1], 2),
        Report.round(inSample[3], 3));
```

```text
in sample: L1 7.3, L2 0.56, pseudo-R^2 0.982
```

Out of sample, by 10-fold cross-validation with its settings:

<!-- R: 804 -->
```java
CrossValidation tenFoldCv = Bart.kFoldCv(x, Response.numeric(y), cvOptions.toBuilder().numChains(1).build(), Grid.builder().k(2).build(),
        10, run);
double[] outOfSample = Report.errors(y, tenFoldCv.predictions().column(0));
System.out.printf("L1_err %s%nL2_err %s%nrmse %s%nPseudoRsq %s%n", Report.signif(outOfSample[0], 7), Report.signif(outOfSample[1], 7),
        Report.signif(outOfSample[2], 7), Report.signif(outOfSample[3], 7));
```

```text
L1_err 15.1047
L2_err 2.382758
rmse 0.1220338
PseudoRsq 0.9230225
```

The hyperparameter $\alpha$ of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5,
which favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of $\alpha$ shows that the default wins:

<!-- R: 819 -->
```java
Grid alphaGrid = Grid.concat(
        Grid.builder().k(2, 3, 5).nu(3).q(0.9).alpha(0.5, 0.95).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(3).q(0.99).alpha(0.5, 0.95).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(10).q(0.75).alpha(0.5, 0.95).numTrees(50, 200).build());
CrossValidation alphaCv = Bart.kFoldCv(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(), alphaGrid, 5, run);
Map<Double, Double> lowest = new TreeMap<>();
for (int g = 0; g < alphaGrid.size(); g++) {
    lowest.merge(alphaGrid.at(g, BartOptions.defaults()).alpha(), alphaCv.errors()[g], Math::min);
}
System.out.println(lowest.keySet().stream().map(String::valueOf).collect(Collectors.joining("      ")));
System.out.println(lowest.values().stream().map(e -> Report.signif(e, 7)).collect(Collectors.joining(" ")));
```

```text
0.5      0.95
0.136275 0.1281597
```

R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = TRUE` draws $k$ along with the trees, so that one model averages over it. The package has the option `sampleK`, and `Bart.bartMachineCV`
has the searches.

The same function can compare the points with shorter chains (R's `cv_chain_share`). `sampleK(true)` gives the variance of the leaf values an inverse
gamma prior. On real classification data this lowered the Brier score about as much as cross-validating $k$, in a few percent of the time; for
regression it made little difference. Predictions are made with `predict`. For the first seven automobiles:


<!-- R: 890 -->
```java
double[] firstSeven = bartMachineCv.predict(xFrame.rows(0, 7).table());
System.out.println(Arrays.stream(firstSeven).mapToObj(v -> Report.round(v, 6)).collect(Collectors.joining(" ")));
```

```text
9.487417 9.773217 9.801512 10.050428 9.673369 9.693852 9.90826
```

New data are matched to the training columns by name, and their factors by the names of the levels.

The line of the summary after the $\hat{R}$ of $f(\mathbf{x})$ is the sampling error of the mean prediction: how far, on average over the same 50
rows, the posterior means are from those of infinitely many such chains, as a squared difference and a share of the variance of $y$. It is estimated
from the variance between the chains, and falls as chains or draws are added. It is not a sign of convergence, as it does not see what is left of the
burn-in.

We recommend 50 trees as a starting point rather than the 200 of Chipman, George and McCulloch (2010): the performance is often similar, and time and
memory are much less. Large values of $m$ do no harm, as the prior shrinks each tree more when there are more of them, but they bring little. For two
classes $k$ is drawn with the trees by default, and for every model the probabilities with which the predictors are chosen for splits are learned from
the data (see *Informed prior information on covariates*). A model that takes long can be built in the background (see *Building in the background*).

**Cross-validation with less work.** With `cvChainShare` of 1/3, the models that only compare settings have chains of a third of the length, and only
the chosen model gets full chains. `shareModels`, when turned off, builds a model for every setting, also for those that differ only in $(\nu, q)$.
They are also built where too few of the reweighted draws would count.

**Searches.** A grid grows quickly with the number of hyperparameters. `search` searches the ranges of the values given instead, with a fixed amount
of work: a random search draws settings at random (Bergstra and Bengio 2012), successive halving starts many settings with short chains and keeps the
best third twice (Jamieson and Talwalkar 2016), and Bayesian optimization tries next what a Gaussian process fitted to the errors so far expects to
improve most (Jones, Schonlau and Welch 1998). `searchBudget` is the work in settings, by default the size of the grid. In our experiments the
searches did not choose better than the grid within its own ranges, where the noise of the cross-validated error is what limits the choice, but they
did when more was searched.

**Drawing $k$.** With `sampleK` the variance $\sigma_\mu^2$ of the leaf values, which $k$ otherwise fixes, has an inverse gamma prior and is drawn in
every Gibbs iteration (He and Hahn 2023). The prior is conjugate, so given the trees and the values $\mu_1, \ldots, \mu_L$ of all their $L$ leaves

$$\sigma_\mu^2 \sim \mathrm{InvGamma}\left(3,\, \beta_\mu\right), \qquad \sigma_\mu^2 \mid \mu_1, \ldots, \mu_L \sim \mathrm{InvGamma}\left(3 + \frac{L}{2},\, \beta_\mu + \frac{1}{2} \sum_{j=1}^{L} \mu_j^2\right).$$

Large leaf values thus raise $\sigma_\mu^2$, which lowers $k$. Each draw corresponds to a $k$, which is $3 / (\sigma_\mu \sqrt{m})$ for classification
and $0.5 / (\sigma_\mu \sqrt{m})$ for regression, whose response is scaled to a range of 1. For regression $\beta_\mu$ is the variance of that
response divided by $2m$. For classification it is $18 / (k^2 m)$ with the $k$ given, so that the prior mean of $\sigma_\mu^2$ is the variance that
this $k$ sets. For two classes a further step moves $k$ and all leaf values together, as $k$ alone mixes slowly. On real classification data drawing
$k$ lowered the Brier score about as much as cross-validating $k$ did, in a few percent of the time. For regression it made little difference, so it
is the default for two classes only.

**More to cross-validate (since version 2.4.0).** `sampleKCvs` adds a drawn $k$ to the fixed values, and `sparseCvs` compares models with and without
the sparse prior. Neither is in the default grid: in a study on 31 simulated and real problems (`calibration/cv_grid_study` in the repository), adding
them, or $k = 7$, lowered the held-out error by at most 0.6% on average, within two standard errors of nothing, for 1.3 to 3.5 times the work.
`predict` and `Bart.kFoldCv` can give the median or the mode of the posterior draws instead of their mean (`SummarizePosteriorVia`; *Transforming the
response*).

**The loss.** By default a regression is judged by the out-of-fold RMSE, which sees only the predicted mean. With the log density as `lossFunction`
(since version 2.4.0) it is judged by the whole predictive distribution, by the mean log predictive density of the held-out responses. On 29 simulated
and real problems (`calibration/cv_log_density`) this chose models whose held-out density was 5% higher on average, with a standard error as large, so
the RMSE remains the default. Neither loss can see credible intervals for $f(\mathbf{x})$ that are too narrow.

When the responses of new data are known, `bartPredictForTestData` gives the predictions and their errors in one call.

## Assumption checking

BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The package has a check for each assumption about the noise, with R's names: `checkAssumptionErrorNormality`,
`checkAssumptionHomoskedasticity` and `checkAssumptionIndependence`. For the sampler see *Convergence of the sampler* below. This section takes the
three in turn on the model of the automobile data. (Whether a linear model would have been enough is a question about the linear model, not an
assumption of BART: see *Is a linear model enough?*, in *Tests*.)

### Mean-zero and normal noise

`checkAssumptionErrorNormality` tests the residuals in two ways: the Shapiro-Wilk test of normality, and the $t$-test of a mean of zero, which is the
one in the model's summary. Its result has the tests and, as `figure`, the normal QQ-plot of the residuals, which the engine draws. Here it is saved
as a PNG file beside this page (in `docs/vignette-figures`). The helper before the check prints the tests, with the digits that R prints; `NA` is a
test without degrees of freedom.

<!-- helper -->
```java
/** The tests of a check, their numbers printed as R prints them. */
class Tests {
    /** The same decimals for all, as many as one of them needs for 7 significant digits, or powers of ten if that takes more than 10 decimals */
    static List<String> column(DoubleStream column) {
        double[] values = column.toArray();
        int decimals = 0;
        for (double v : values) {
            if (v != 0 && !Double.isNaN(v)) {
                String text = String.format("%." + Math.max(0, 6 - (int) Math.floor(Math.log10(Math.abs(v)))) + "f", v);
                decimals = Math.max(decimals, text.contains(".") ? text.replaceAll("0+$", "").length() - text.indexOf('.') - 1 : 0);
            }
        }
        String format = decimals > 10 ? "%.6e" : "%." + decimals + "f";
        return Arrays.stream(values).mapToObj(v -> Double.isNaN(v) ? "NA" : String.format(format, v)).toList();
    }
    static void print(AssumptionChecks checks) {
        List<AssumptionTest> tests = checks.tests();
        List<String> statistic = column(tests.stream().mapToDouble(AssumptionTest::statistic));
        List<String> df = column(tests.stream().mapToDouble(AssumptionTest::df));
        List<String> pValue = column(tests.stream().mapToDouble(AssumptionTest::pValue));
        System.out.printf("%16s %13s %3s %12s %4s%n", "test", "statistic", "df", "p_value", "n");
        for (int i = 0; i < tests.size(); i++) {
            System.out.printf("%16s %13s %3s %12s %4d%n", tests.get(i).test(), statistic.get(i), df.get(i), pValue.get(i), tests.get(i).n());
        }
    }
}
```

<!-- R: 921 -->
```java
AssumptionChecks normality = bartMachineCv.checkAssumptionErrorNormality();
Tests.print(normality);
normality.figure().savePng(figures.resolve("residuals_qq.png"), 600, 450);
```

```text
            test     statistic  df      p_value    n
    shapiro_wilk    0.98316047  NA   0.04885482  160
t_test_mean_zero   -0.02000836  NA   0.98406179  160
```

![Normal QQ-plot of the residuals](vignette-figures/residuals_qq.png)

The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's `qqline` does.

The residuals are not the noise: BART shrinks them, and they depend on each other. In simulations with normal noise the Shapiro-Wilk test nevertheless
keeps its level, and loses little power against the same test applied to the noise itself, which only a simulation can do (`calibration/normality/` in
the repository). The $t$-test says nothing about the noise: the residuals of a BART model average almost exactly zero by construction, and it did not
reject once in these 1,400 data sets. The table has the percentage of data sets in which the Shapiro-Wilk test rejected at the 5% level:

| Noise | Residuals, n = 200 | Residuals, n = 500 | The noise itself, n = 200 | The noise itself, n = 500 |
|---|---|---|---|---|
| normal (should be about 5%) | 5.0 | 6.0 | 4.5 | 6.0 |
| t, 5 degrees of freedom | 69.0 | 95.0 | 80.0 | 97.0 |
| t, 3 degrees of freedom | 95.0 | 100.0 | 99.0 | 100.0 |
| skewed (chi-squared with 4 degrees of freedom, centered) | 100.0 | 100.0 | 100.0 | 100.0 |
| 5% of the records with 4 times the sd | 92.0 | 100.0 | 96.0 | 100.0 |
| uniform | 98.0 | 100.0 | 100.0 | 100.0 |

The mean of these data is $5x_1 + 3x_2$ with $x_1, x_2, x_3$ uniform, the noise has variance 1, and the models have one chain. There were 200 data
sets with normal noise and 100 with each other noise. The standard error is at most 1.7 points for normal noise and 4.6 otherwise.

### Constant variance

`checkAssumptionHomoskedasticity` takes the training data, which a model does not keep, and tests in three ways whether the noise has the same
variance everywhere. Its figure shows the residuals against the fitted values:

<!-- R: 981 -->
```java
AssumptionChecks variance = bartMachineCv.checkAssumptionHomoskedasticity(x, HomoskedasticityOptions.defaults().withSeed(1), run);
Tests.print(variance);
variance.figure().savePng(figures.resolve("residuals_vs_fitted.png"), 600, 450);
```

```text
            test     statistic  df      p_value    n
   breusch_pagan    45.5803200  33   0.07127775  160
           white     1.1537656   2   0.56164641  160
            bart     0.1970375  NA   0.50980392  160
```

![Residuals against the fitted values](vignette-figures/residuals_vs_fitted.png)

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
  any way, also on a predictor that is not in the mean, at the cost of `numPermutations` short fits.

On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.

The tests use the model's in-sample residuals. Residuals of models of the other folds, `withResiduals("out_of_fold")`, seem the better choice, as
those in the sample are shrunk toward zero, but a study of the error rates (`calibration/heteroskedasticity/` in the repository) showed the opposite:
under constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The
models of the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's
does not. The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White
find variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.

| Standard deviation of the noise | Rows | Breusch-Pagan | White | BART |
|---|---|---|---|---|
| constant (should be about 5%), in-sample residuals | 200 | 5.5% | 5.0% | 4.0% |
| | 500 | 3.0% | 4.0% | 2.5% |
| constant, out-of-fold residuals | 200 | 9.5% | 8.0% | 12.5% |
| | 500 | 5.0% | 6.0% | 5.5% |
| a fan, `0.05 + 2.5 * x1^2` | 200 | 100% | 99% | 90% |
| | 500 | 100% | 100% | 100% |
| linear in `x1`, `0.5 + x1` | 200 | 97% | 87% | 47% |
| | 500 | 100% | 100% | 61% |
| U-shaped in `x1`, `0.2 + 2 * abs(x1 - 0.5)` | 200 | 10% | 74% | 59% |
| | 500 | 8% | 98% | 89% |
| U-shaped in `x3`, which is not in the mean, `0.2 + 2 * abs(x3 - 0.5)` | 200 | 10% | 4% | 69% |
| | 500 | 7% | 4% | 89% |

These are the shares of rejections at the 5% level. The mean of these data is $5x_1 + 3x_2$ with $x_1, x_2, x_3$ uniform, the models have the default
settings and one chain, and the BART test has 39 permutations. There were 200 data sets for each $n$ under constant variance, and 100 for each design
and $n$ otherwise; the other designs have in-sample residuals.

Choosing `heteroskedastic(true)` because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when $n$ is small. Since the heteroskedastic model contains the model with one $\sigma^2$, fitting it whenever prediction intervals
matter is a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.

Cross-validation can make the choice between one $\sigma^2$ and a varying one (since version 2.4.0): `heteroskedasticCvs` compares both kinds of
models by their out-of-fold log predictive density. In a study on simulated and real data (`calibration/cv_log_density` in the repository) it took the
heteroskedastic model in every replicate where the noise varied clearly, in 25% where it varied little and in 1% where it was constant, and the 95%
prediction intervals covered 93% of the responses in the third of the rows with the most noise, against 85% with one $\sigma^2$.

The predicted mean can get worse or better. Where a small group of rows has responses far from the rest, the heteroskedastic model can explain them by
a large noise variance instead of a jump of the mean, and then gives them little weight. At the same settings its held-out RMSE was about 20% to 25%
higher on 2 of 10 real data sets and 29% lower on another, so compare the RMSE of both kinds of model when the predicted mean matters. A smaller
`variancePriorSd` (since version 2.4.0) can then help. It is the prior standard deviation of $\log s^2(\mathbf{x})$, 1.5 by default, so that
$s(\mathbf{x})$ lies a priori with a probability of about 95% within a factor of $\exp(1.5) = 4.5$ of the prior estimate of $\sigma$; a smaller value
pulls $s(\mathbf{x})$ towards a constant. In a study on 78 problems (`calibration/variance_prior_sd`) the held-out RMSE at 0.75 was 5% lower than at
1.5 on average and 2% lower on the real data sets, but the 95% prediction intervals covered 92.8% instead of 94% of the responses in the third of the
rows with the most noise.

For a positive, right-skewed response, a model of its logarithm is another remedy (see *Transforming the response*). The heteroskedastic model is not
for a response with many equal values, such as many zeros: where all responses of a region are equal, $s(\mathbf{x})$ can shrink to almost 0 there,
and new responses that differ then have practically no density (`calibration/hetero_noise_collapse`). Use a hurdle model (see *Responses with many
zeros*), a model of counts (see *Counts*) or, for few ordered levels, an ordinal model (see *Ordinal responses*).

### Independence of the rows

BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. `checkAssumptionIndependence` takes three kinds, each with a value per training row:

- `withOrder`, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the
  Durbin-Watson statistic (Durbin and Watson 1950);
- `withGroups`, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The
  statistic is the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups;
- `withCoordinates`, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).

For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
(`calibration/independence/` in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
out.

R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The package draws nothing here: `checkAssumptionIndependence` gives the tests and the residuals.

The automobile data have no order, but cars of the same body style could share something that the predictors miss:

<!-- R: 1119 -->
```java
IndependenceOptions byBodyStyle = IndependenceOptions.defaults().withGroups(Arrays.asList(automobile.texts("body_style"))).withSeed(1);
Tests.print(bartMachineCv.checkAssumptionIndependence(byBodyStyle, run));
```

```text
            test     statistic  df      p_value    n
          groups  -0.000748279  NA        0.390  160
     bart_groups   0.018469780  NA        0.625  160
```

There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:

<!-- R: 1133 -->
```java
Frame schools = Frame.read(data.resolve("independence_groups.csv"));
BartOptions studentOptions = BartOptions.builder().numChains(1).seed(7).build();
BartModel students = Bart.bartMachine(schools.without("school", "score").table(), Response.numeric(schools.numbers("score")), studentOptions, run);
IndependenceOptions bySchool = IndependenceOptions.defaults().withGroups(Arrays.asList(schools.texts("school"))).withSeed(7);
Tests.print(students.checkAssumptionIndependence(bySchool, run));
```

```text
            test     statistic  df      p_value    n
          groups     0.7593042  NA        0.005  300
     bart_groups     0.7672892  NA        0.025  300
```

Both tests reject, each with the smallest $p$ value its permutations allow. The remedy is a random intercept for each school (`randomIntercepts`),
which needs the school as a column of the training data. On every fifth student, held out, it predicts much better:

<!-- R: 1155 -->
```java
Frame training = schools.rows(IntStream.range(0, schools.rows()).filter(i -> i % 5 != 4).toArray());
Frame newStudents = schools.rows(IntStream.range(0, schools.rows()).filter(i -> i % 5 == 4).toArray());
Response trainingScores = Response.numeric(training.numbers("score"));
double[] newScores = newStudents.numbers("score");
BartModel plainS = Bart.bartMachine(training.without("school", "score").table(), trainingScores, studentOptions, run);
ExtendedOptions perSchool = ExtendedOptions.builder().randomIntercepts("school").build();
ExtendedModel interceptS = Bart.bartMachineExtended(training.without("score").table(), trainingScores, studentOptions, perSchool, run);
double[] plainMean = plainS.predict(newStudents.without("school", "score").table());
double[] interceptMean = interceptS.predict(newStudents.without("score").table(), 0.95, false, run).get("mean");
System.out.printf("out-of-sample RMSE: plain %.3f, random intercepts %.3f%n", Bart.regressionErrors(newScores, plainMean).rmse(),
        Bart.regressionErrors(newScores, interceptMean).rmse());
```

```text
out-of-sample RMSE: plain 2.616, random intercepts 1.232
```

The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:

<!-- R: 1176 -->
```java
Frame readings = Frame.read(data.resolve("independence_order.csv"));
BartOptions seedEight = BartOptions.builder().numChains(1).seed(8).build();
BartModel dayModel = Bart.bartMachine(readings.without("ozone").table(), Response.numeric(readings.numbers("ozone")), seedEight, run);
double[] dayNumbers = IntStream.rangeClosed(1, readings.rows()).asDoubleStream().toArray();
Tests.print(dayModel.checkAssumptionIndependence(IndependenceOptions.defaults().withOrder(dayNumbers).withSeed(8), run));
```

```text
            test     statistic  df      p_value    n
       ljung_box   101.7917255  10 2.385169e-17  200
   durbin_watson     1.0913357  NA 5.000000e-03  200
      bart_order     0.4101098  NA 2.500000e-02  200
```

And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:

<!-- R: 1191 -->
```java
Frame landPlots = Frame.read(data.resolve("independence_coordinates.csv"));
BartModel land = Bart.bartMachine(landPlots.without("east", "north", "yield").table(), Response.numeric(landPlots.numbers("yield")), seedEight, run);
double[] east = landPlots.numbers("east"), north = landPlots.numbers("north");
Matrix place = Matrix.of(IntStream.range(0, east.length).mapToObj(i -> new double[] {east[i], north[i]}).toArray(double[][]::new));
Tests.print(land.checkAssumptionIndependence(IndependenceOptions.defaults().withCoordinates(place).withSeed(8), run));
```

```text
            test     statistic  df      p_value    n
        morans_i     0.3904200  NA        0.005  200
bart_coordinates     0.5680455  NA        0.025  200
```

Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
a drift or a surface; bartMachine has no model of autocorrelated noise.

This table has the percentage of data sets in which each test rejected at the 5% level in the study named above:

| Structure | Test | Independent, n = 200 | Independent, n = 500 | Strong, n = 200 | Strong, n = 500 | Weak, n = 200 | Weak, n = 500 |
|---|---|---|---|---|---|---|---|
| order | `durbin_watson` | 4.5 | 6.5 | 100 | 100 | 72.6 | 98.6 |
| order | `ljung_box` | 4.0 | 5.5 | 100 | 100 | 35.8 | 83.5 |
| order | `bart_order` | 4.5 | 4.5 | 99 | 100 | 44.5 | 59.0 |
| groups | `groups` | 4.0 | 3.5 | 97 | 100 | 32.0 | 63.3 |
| groups | `bart_groups` | 4.5 | 3.0 | 94 | 100 | 28.3 | 55.1 |
| coordinates | `morans_i` | 6.5 | 2.5 | 100 | 100 | 75.1 | 98.4 |
| coordinates | `bart_coordinates` | 1.5 | 5.0 | 98 | 100 | 61.8 | 93.9 |

Independent noise should give about 5 (200 data sets). Strong dependence (100 data sets) is an autocorrelation of 0.5, an intraclass correlation of
0.2, and a spatial Gaussian process with half of the variance. Weak dependence (1,000 data sets) is 0.2, 0.05 and a fifth of the variance. The
standard error is at most 1.8 points for independent noise, 2.4 for strong and 1.6 for weak dependence. For these designs the first test of each
structure was the most powerful; the BART tests are meant for other shapes too, such as a drift in time, which the designs do not contain.


## Convergence of the sampler

BART also needs its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots; the package has each of them: the draws of
$\sigma^2$ by iteration (the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band), the share of accepted
Metropolis-Hastings proposals in each iteration (a color per chain), and the average number of nodes and the average depth of the trees in each kept
draw:

```java
ConvergencePlots plots = Plots.plotConvergenceDiagnostics(bartMachineCv);
plots.sigsqs().savePng(figures.resolve("convergence_sigsqs.png"), 600, 420);
plots.mhAcceptance().savePng(figures.resolve("convergence_acceptance.png"), 600, 420);
plots.numNodes().savePng(figures.resolve("convergence_num_nodes.png"), 600, 420);
plots.treeDepths().savePng(figures.resolve("convergence_depths.png"), 600, 420);
```

![sigma^2 by iteration](vignette-figures/convergence_sigsqs.png) ![Acceptance](vignette-figures/convergence_acceptance.png) ![Number of
nodes](vignette-figures/convergence_num_nodes.png) ![Tree depth](vignette-figures/convergence_depths.png)

Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.

### Multiple chains

`numChains` sets the number of chains. Each has its own burn-in of `numBurnIn` iterations and draws `numSamples / numChains` (rounded up) samples,
which are pooled. With `dispersedStarts(true)`, each chain starts from trees drawn from the tree prior instead of from stumps, so that the chains
start in different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al. (2024) show
that the number of iterations the BART sampler needs to reach the region of high posterior probability grows with $n$, and that splitting a fixed
budget of draws among several chains lowers the RMSE and improves the coverage of credible intervals.

We illustrate with the Friedman function (equation (8) below) with $n = 500$ and $p = 10$ predictors, five of which are noise. `convergence()` gives
the rank-normalized split $\hat{R}$ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the draws of $\sigma^2$:

<!-- R: 1321 -->
```java
Frame friedman = Frame.read(data.resolve("friedman_chains.csv"));
DataTable xFr = friedman.without("y").table();
double[] yFr = friedman.numbers("y");
BartModel bartMachineFr = Bart.bartMachine(xFr, Response.numeric(yFr), BartOptions.builder().numChains(4).dispersedStarts(true).seed(1).build(), run);
Convergence fr = bartMachineFr.convergence();
System.out.printf("%d chains of %d post burn-in draws each, started from trees drawn from the prior%n", bartMachineFr.numChains(),
        bartMachineFr.numDraws() / bartMachineFr.numChains());
System.out.printf("  sigsq       R-hat %.3f  ESS bulk %d  ESS tail %d%n", fr.rhat(), Math.round(fr.essBulk()), Math.round(fr.essTail()));
```

```text
4 chains of 250 post burn-in draws each, started from trees drawn from the prior
  sigsq       R-hat 1.177  ESS bulk 16  ESS tail 42
```

`bartMachineConvergenceDiagnostics()`, R's `bart_machine_convergence_diagnostics`, computes the same for the number of leaves of the sum of trees in
each iteration and for the posterior draws of $f(\mathbf{x})$ at 50 evenly spaced training rows (from the training data, which a model does not keep),
and for each quantity the largest Geweke $|z|$ over the chains, a within-chain test that compares the mean of the first 10% of a chain's draws with
the mean of its last 50%, and so works even with a single chain. Its text is R's `print()` of them:

<!-- R: 1321 -->
```java
System.out.print(bartMachineFr.bartMachineConvergenceDiagnostics(xFr, ConvergenceOptions.defaults(), run.numThreads()));
```

```text
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, started from trees drawn from the prior
  sigsq        R-hat   1.177  ESS bulk      16  ESS tail      42  Geweke max|z| 10.60  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.288  ESS bulk      11  ESS tail      50  Geweke max|z|  5.59  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 50 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.314, max 1.790;  ESS bulk: min 6;  ESS tail: min 14
    50 of 50 rows with R-hat > 1.01: 480 (1.790), 21 (1.766), 235 (1.723), 327 (1.720), 32 (1.574), 469 (1.544), 276 (1.521), 72 (1.511), 11 (1.497), 82 (1.480), ...
    Geweke max|z|: median 5.51, max 17.84;  48 of 50 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 50 of 52 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.
```

Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so $\hat{R}$ is often
above 1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error
on held-out data. In our calibration study (4 chains of the default lengths) the largest $\hat{R}$ of a fit, over $\sigma^2$, the number of leaves and
$f(x)$, had a median of 1.8 and 1.3 in two collections of real regressions and of 1.15 in binary classification. No value separates good fits from bad
ones. Worry if the predictions you report, or the held-out error, change noticeably with the seed, and then use more chains or more draws. The plot of
the draws of $\sigma^2$ shows their slow descent in the first chain:

```java
Plots.plotConvergenceDiagnostics(bartMachineFr, "sigsqs").sigsqs().savePng(figures.resolve("convergence_chains_sigsqs.png"), 800, 450);
```

![sigma^2 of the four chains](vignette-figures/convergence_chains_sigsqs.png)

Successive draws of a chain are strongly autocorrelated. With `thin(20)`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:

<!-- R: 1471 -->
```java
BartModel bartMachineThin = Bart.bartMachine(xFr, Response.numeric(yFr),
        BartOptions.builder().numChains(4).dispersedStarts(true).thin(20).seed(1).build(), run);
Convergence thin = bartMachineThin.convergence();
System.out.printf("sigsq: rhat %s ess_bulk %s ess_tail %s%n", Report.round(thin.rhat(), 2), Report.round(thin.essBulk(), 2),
        Report.round(thin.essTail(), 2));
```

```text
sigsq: rhat 1.17 ess_bulk 16.2 ess_tail 68.51
```

The first two rows of its `bartMachineConvergenceDiagnostics()`, as R's vignette shows them:

<!-- R: 1471 -->
```java
Results diagnostics = bartMachineThin.bartMachineConvergenceDiagnostics(xFr, ConvergenceOptions.defaults(), run.numThreads()).values();
double[] rhat = diagnostics.get("rhat"), essBulk = diagnostics.get("ess_bulk"), essTail = diagnostics.get("ess_tail");
System.out.println("  rhat ess_bulk ess_tail");
for (int i = 0; i < 2; i++) {
    System.out.printf("%d %s %s %s%n", i + 1, Report.round(rhat[i], 2), Report.round(essBulk[i], 2), Report.round(essTail[i], 2));
}
```

```text
  rhat ess_bulk ess_tail
1 1.17 16.2 68.51
2 1.05 63.85 596.95
```

The rows are $\sigma^2$ and the number of leaves. The $\hat{R}$ of the number of leaves fell from 1.29 to 1.05 and that of $\sigma^2$ stayed at about
1.17 (1.18 without thinning), and the effective sample sizes rose (from 16 and 11), with the same 1,000 draws. The chains still do not agree fully, so
thinning does not replace a longer burn-in. With `numWarmStart(5)`, the first 5 burn-in iterations instead draw every tree from the root down, scoring
the split values of all predictors (He and Hahn 2023), which can be a much faster way to a good start.

Chains that all start from stumps could in principle agree and still share the same bias. In our study on the data sets of *Calibration and other
packages*, however, chains started from stumps forgot their start within about 25 iterations, and `dispersedStarts(true)`, used here, neither improved
accuracy nor made non-convergence more visible.

A longer burn-in brings the chains to the posterior, but that posterior need not predict better. On Friedman data with $n = 200$ and the defaults,
$\sigma^2$ keeps falling for 10,000 to 25,000 iterations and then stays near 0.56, although the true $\sigma^2$ is 1 (eight chains of 200,000
iterations, chain means 0.52 to 0.59). The trees do not grow meanwhile (about 124 leaves in all throughout); they fit more of the noise. This is the
posterior of the model, not a fault of the sampler: the sampler passes an exact check of $\sigma^2$ and of several trees on a small problem, and the R
packages dbarts and BART drift the same way, to a level that depends on the candidate split values (dbarts 0.69 with its grid of 100 cut points and
0.61 with all data values as cut points, bartMachine 0.67 with `numCuts` of 100).

Over 20 such data sets, 20,000 burn-in iterations instead of 250 lowered the mean of $\sigma^2$ from 0.96 to 0.59 and the coverage of 95% prediction
intervals from 0.964 to 0.922 (standard error of the difference 0.005), and made the RMSE of $f$ 2.5% worse. With $n = 1{,}000$ the RMSE was 13.5%
worse and the coverage fell from 0.972 to 0.940 (10 data sets; BART on one of them: 18% worse). With $n = 200$, 200 trees or the more informative
prior on $\sigma^2$ of $\nu = 10$ and $q = 0.75$ made the burn-in matter little (coverage 0.958 and 0.955, and 0.980 and 0.972), but not with
$n = 1{,}000$ (RMSE 9% and 11% worse). So the default burn-in of 250 iterations is not raised: a large $\hat{R}$ of $\sigma^2$ at the default chain
lengths is expected, and what to check is the held-out error and the coverage. The code and results are in the repository, `calibration/sigma_drift/`.
Why bartMachine does not find the end of the burn-in by itself, and what to do instead, is told on [a page for all
languages](https://kapelner.github.io/bartMachine/articles/burn-in.html).

Where 250 iterations are far too few, the start from good trees (`numWarmStart(5)`) helped as much as thousands more or beyond that: on a data set
with 1,000 predictors, of which three matter, the RMSE fell from 7.1 to 1.3, against 5.3 with 2,000 burn-in iterations.

Whether a longer burn-in helps on your data, cross-validation can tell. We compare 250, 1,000 and 4,000 burn-in iterations on 1,000 records of ten
predictors, for two responses: the smooth Friedman function, and a function with jumps and little noise. Every value gets the same five folds
(`foldsVec`), in which the rows take turns. The data are simulated by R and read from a file. The errors are out-of-fold RMSEs:

<!-- R: 1413 -->
```java
Frame burn = Frame.read(data.resolve("burn_in.csv"));
DataTable xBurn = burn.without("smooth", "jumps").table();
int[] burnIn = {250, 1000, 4000};
int[] rowFolds = IntStream.range(0, 1000).map(i -> i % 5).toArray();
System.out.printf("%6s%6d%6d%6d%n", "", burnIn[0], burnIn[1], burnIn[2]);
for (String name : List.of("smooth", "jumps")) {
    System.out.printf("%-6s", name);
    for (int b : burnIn) {
        BartOptions burnOptions = BartOptions.builder().numBurnIn(b).numChains(4).seed(1).build();
        CrossValidation burnCv = Bart.kFoldCv(xBurn, Response.numeric(burn.numbers(name)), burnOptions, Grid.builder().build(), rowFolds, run);
        System.out.printf("%6.3f", burnCv.rmse()[0]);
    }
    System.out.println();
}
```

```text
         250  1000  4000
smooth 1.184 1.157 1.197
jumps  1.080 0.967 1.114
```

For the smooth function, 4,000 iterations were the worst choice; for the one with jumps, 1,000 beat 250. Both results came back with three more seeds.
The small difference between 250 and 1,000 for the smooth function did not: it changed its sign. So trust a difference only if it comes back with
another seed.

## Building in the background

Long chains on a large data set can take minutes or hours. The engine can run them on threads of its own, so Java need not wait for the model: you can
see how far it is, end it early once there are enough draws, or do something else in the meantime. These are the functions for it, in the order in
which you may need them:

- `Bart.bartMachineNoWait` starts the chains and returns at once.
- `bartMachineProgress` tells how many draws there are, how long the rest will take and how well the chains agree so far.
- `bartMachineWatch` plots the draws and renews the plot until the build has ended.
- `bartMachineStop` ends the chains early and keeps their draws.
- `bartMachineWait` waits for the end and returns the model.

We build the same model of the automobile data twice: once we let it end by itself, and once we stop it by hand. With `thin(100)` each chain runs for
100,250 iterations, which gives us some seconds to watch.

### A natural end

The call returns after a moment, long before the draws are made:

```java
BartOptions longChains = BartOptions.builder().numSamples(4000).thin(100).numChains(4).seed(1).build();
BartMachineBuild<BartModel> naturalBuild = Bart.bartMachineNoWait(x, Response.numeric(y), longChains, run);
```

`bartMachineProgress` can be called at any time. Here we look every two seconds until the chains are done:

```java
while (true) {
    Thread.sleep(2000);   // ... do something else ...
    BuildProgress now = naturalBuild.bartMachineProgress();   // now.progress(), now.numSamplesCompleted(), ...; println(naturalBuild) prints R's message
    if (now.done()) {
        break;
    }
}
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

```java
BartModel natural = naturalBuild.bartMachineWait();
```

### Convergence in the meantime

The last two lines of each message are about the draws made after the burn-in so far. The first gives the split $\hat{R}$ and the effective sample
size (ESS) of *Multiple chains*, with the same number of draws from every chain: for $f(\mathbf{x})$ at 50 training rows, of which it shows the
largest $\hat{R}$ and the smallest ESS, and for $\sigma^2$. The second is the sampling error of the mean prediction. When the build is done, as in the
last message above, the $\hat{R}$ of $f(\mathbf{x})$ and the sampling error are those of the summary of the model. (While a long build runs, $\hat{R}$
is of at most 20,000 of its draws.)

<!-- R: 1588 -->
```java
Results naturalValues = natural.summaryValues().values();
System.out.printf("rhat %.6e, sampling_error %.6e%n", naturalValues.scalar("rhat"), naturalValues.scalar("sampling_error"));
```

```text
rhat 1.009105e+00, sampling_error 7.623546e-06
```

`bartMachineProgress` also returns these numbers. `bartMachineWatch` plots the draws of $\sigma^2$ so far and renews the plot every five seconds until
the build has ended; your function gets each plot, and here the last one is saved:

```java
BartOptions unthinned = BartOptions.builder().numSamples(4000).numChains(4).seed(1).build();
try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(x, Response.numeric(y), unthinned, run)) {
    BuildProgress last = build.bartMachineWatch(5.0, now -> true);   // a window of yours could show now.figure() here
    last.figure().orElseThrow().savePng(figures.resolve("background_watch.png"), 1000, 570);
}
```

![Draws of a build in the background](vignette-figures/background_watch.png)

The figure is its last plot: $\sigma^2$ by iteration, one line per chain. The gray line marks the end of the burn-in, and the subtitle gives the
$\hat{R}$ and the effective sample size of the draws after it. While the chains run, the lines grow to the right. These chains are not thinned, so
their 1,000 draws each agree less well ($\hat{R}$ of $f(\mathbf{x})$ 1.31) than those of the model above, which are 100 iterations apart. Interrupting
the watching does not end the build.

These numbers only inform; nothing stops by itself. The sampling error does not see what is left of the burn-in. A small $\hat{R}$ does not prove
convergence, and a large one, which is common for BART, does not mean that the model predicts badly. In our study, rules that ended the burn-in by the
convergence of the chains hardly ever ended it except where the chains were already good after 250 iterations, and where they did not, the longer
burn-in made the predictions worse for one function and better for another (the [page on the
burn-in](https://kapelner.github.io/bartMachine/articles/burn-in.html) has these studies). If you stop when $\hat{R}$ looks good, that is optional
stopping: the $\hat{R}$ of the stopped model is then too optimistic.

### A manual stop

The same model again, but now we do not have the patience:

```java
BartMachineBuild<BartModel> manualBuild = Bart.bartMachineNoWait(x, Response.numeric(y), longChains, run);
Thread.sleep(2000);
BartModel manual = manualBuild.bartMachineStop().bartMachineWait();
if (manual.numDraws() < 1 || manual.numDraws() >= 4000) {
    throw new IllegalStateException("the model is not shorter");
}
```

The draws made after the burn-in stay, the same number from every chain: those that are a little behind first catch up with the furthest one. Chains
that are less than half as far, such as those still waiting for a free core, are left out. A model that is stopped during the burn-in has no draws, so
`bartMachineWait` then gives an error.

### The two models

The model that ended by itself has all 4,000 draws. Here are their number, the $\hat{R}$ and the effective sample size of $\sigma^2$, and the error in
the training data:

<!-- R: 1657 -->
```java
Convergence sigsq = natural.convergence();
System.out.println("draws rhat ess_bulk rmse_train");
System.out.printf("%5d %.2f %8.2f %10.3f%n", natural.numDraws(), sigsq.rhat(), sigsq.essBulk(), naturalValues.scalar("rmse"));
```

```text
draws rhat ess_bulk rmse_train
 4000 1.00  1187.91      0.059
```

When R's vignette was made, the model that was stopped had 880 draws, about a fifth, an $\hat{R}$ of 1.02 and an effective sample size of 314, and the
same error in the training data. So its intervals are a little less precise. How many draws there are at a manual stop depends on how fast the
computer is and on when you stop, so this page does not print them. But a stopped model is not lost to reproducibility: it is exactly the one that a
run with that many draws gives.

<!-- R: 1681 -->
```java
BartModel again = Bart.bartMachine(x, Response.numeric(y), longChains.toBuilder().numSamples(manual.numDraws()).numChains(manual.numChains()).build(), run);
System.out.println(Arrays.equals(again.predict(x), manual.predict(x)));
```

```text
true
```

Four more things are good to know:

- A model can be saved when `bartMachineWait` has returned it, not while it is built. The chains end with the program.
- The threads of the chains are those of the call that started them. Leave one or two cores free if you want to go on working in the meantime.
- Building in the background works for the other kinds of models too: responses with more than two classes, the cross-validation of hyperparameters
  and the models of *Models built on the fits*. If a model has several forests, a stop leaves all of them with the same draws. Where one step needs
  the result of another, a stop before the last step is an error, because there is nothing to use yet: the folds of a cross-validation come before the
  final model, and the propensity scores before the effects.
- Only `Bart.kFoldCv` cannot run in the background: it returns errors, not a model, and some of the folds alone would give none.

## Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of $f(\mathbf{x})$, and their quantiles are
*credible intervals* for the conditional expectation of $y$. *Prediction intervals* for a new response add the noise: given a posterior sample, a new
response is normal around its prediction with that sample's $\sigma^2$, so the posterior predictive distribution is a mixture of as many normal
distributions as there are samples, and the interval has its quantiles as ends. For the 100th automobile:

<!-- R: 1725 -->
```java
DataTable row100 = xFrame.rows(99).table();
Intervals credible = bartMachineCv.calcCredibleIntervals(row100, 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(credible.lower()[0], 2) + " " + Report.round(credible.upper()[0], 2));
```

```text
ci_lower ci_upper
8.75 8.99
```

<!-- R: 1733 -->
```java
Intervals prediction = bartMachineCv.calcPredictionIntervals(row100, 0.95);
System.out.println("pi_lower pi_upper\n" + Report.round(prediction.lower()[0], 2) + " " + Report.round(prediction.upper()[0], 2));
```

```text
pi_lower pi_upper
8.66 9.07
```

The prediction interval is wider, as it has the noise too. `bartMachineGetPosterior()` returns the draws themselves, a row per row of the data and a
column per draw, from which any posterior summary can be computed.

How often do the intervals contain their target? When $f$ is known this can be checked: a credible interval should be compared with the true
$f(\mathbf{x})$, a prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and
10,000 new observations (drawn by R with `set.seed(13)`):

<!-- R: 1771 -->
```java
Frame test = Frame.read(data.resolve("friedman_intervals_test.csv"));
DataTable xTest = test.without("y", "f").table();
double[] fTest = test.numbers("f"), yTest = test.numbers("y");
Intervals ci = bartMachineFr.calcCredibleIntervals(xTest, 0.95);
long fCovered = IntStream.range(0, fTest.length).filter(i -> ci.lower()[i] <= fTest[i] && fTest[i] <= ci.upper()[i]).count();
System.out.println((double) fCovered / fTest.length);
```

```text
0.9733
```

<!-- R: 1778 -->
```java
Intervals pred = bartMachineFr.calcPredictionIntervals(xTest, 0.95);
long yCovered = IntStream.range(0, yTest.length).filter(i -> pred.lower()[i] <= yTest[i] && yTest[i] <= pred.upper()[i]).count();
System.out.println((double) yCovered / yTest.length);
```

```text
0.9705
```

The 95% credible intervals contain the true $f(\mathbf{x})$ for 97.33% of the new observations, and the 95% prediction intervals contain the new
response for 97.05%. The plots show the first 500 of them, against the true $f(\mathbf{x})$ and against $y$; a blue dot is a value inside its
interval, a red cross one outside:

```java
DataTable xShown = test.without("y", "f").rows(0, 500).table();
double[] fShown = Arrays.copyOf(fTest, 500), yShown = Arrays.copyOf(yTest, 500), yHatShown = bartMachineFr.predict(xShown);
Plots.plotYVsYhat(fShown, yHatShown, bartMachineFr.calcCredibleIntervals(xShown, 0.95), Plots.IntervalKind.CREDIBLE, 0.95, false)
        .savePng(figures.resolve("y_vs_yhat_credible.png"), 600, 500);
Plots.plotYVsYhat(yShown, yHatShown, bartMachineFr.calcPredictionIntervals(xShown, 0.95), Plots.IntervalKind.PREDICTION, 0.95, false)
        .savePng(figures.resolve("y_vs_yhat_prediction.png"), 600, 500);
```

![Credible intervals against the true f(x)](vignette-figures/y_vs_yhat_credible.png) ![Prediction intervals against
y](vignette-figures/y_vs_yhat_prediction.png)

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true $f(\mathbf{x})$ only 91% of the time for $n = 250$ and 86% for
$n = 1{,}000$; with four chains and the same number of draws, 98% and 97%. In R a model has one chain per core unless `num_chains` is set; in this
package one per thread. Set `numChains(4)` or more whenever intervals matter; the chains do not need several threads, although they run faster on
them.

In the sample, prediction intervals cover too often, since the model was fit to the same responses; that is why new observations are used here.
*Calibration and other packages* reports the coverage over many data sets. One chain explores only part of the posterior, and the larger the data set,
the smaller that part. With one chain, prediction intervals also covered somewhat too little (92% and 94%, against 96% and 97% with four chains).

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

<!-- R: 1874 -->
```java
CheckOptions checking = CheckOptions.builder().seed(1).build();
System.out.print(bartMachineCv.checkCalibration(x, checking, run));
```

```text
      test  statistic df   p_value   n
1 location  0.6445189 NA 0.5192390 160
2   spread -0.6759022 NA 0.4991028 160
3 skewness -0.9290196 NA 0.3528789 160
4  omnibus  1.7353259  3 0.6291088 160
5 coverage  3.6571429  3 0.3009458 160

share of the responses in the 90% prediction interval, by the size of the prediction:
 from    to  n coverage lower upper
 8.62  8.88 40    0.925 0.801 0.974
 8.88  9.12 40    0.925 0.801 0.974
 9.14  9.64 40    0.825 0.681 0.913
 9.65 10.27 40    0.825 0.681 0.913
```

The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. `location` is positive if the
responses are higher than predicted, `spread` is positive if the intervals are too narrow and negative if they are too wide, and `omnibus` is the sum
of the three squares. `coverage` tests whether the 90% intervals hold equally for small and for large predictions; the table below the tests has their
coverage in four groups by the size of the prediction. None of the tests finds anything here: the 50%, 80% and 95% intervals of the held-out rows
contain 53.1%, 81.2% and 91.9% of the prices.

The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise or nonparametric errors, where a
test of normal residuals does not apply, and for counts. Models of a quantile have no predictive distribution and are refused. We use counts to show a
model that fails. `Bart.bartMachineCount` fits Poisson and negative binomial models with the log-linear BART of Murray (2021). The data below, 400
counts drawn by R with `set.seed(1)` (in `data/counts.csv`), vary more than a Poisson distribution allows:

<!-- R: 1903 -->
```java
Frame countData = Frame.read(data.resolve("counts.csv"));
DataTable xCount = countData.without("y").table();
BartOptions countFits = BartOptions.builder().seed(1).build();
WrapperModel poisson = Bart.bartMachineCount(xCount, countData.numbers("y"), countFits, WrapperOptions.defaults(), run);
WrapperModel negativeBinomial = Bart.bartMachineCount(xCount, countData.numbers("y"), countFits,
        WrapperOptions.builder().family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).build(), run);
ModelCheck calibration = poisson.checkCalibration(xCount, checking, run);
System.out.print(calibration);
calibration.figure().savePng(figures.resolve("calibration_poisson.png"), 600, 450);
negativeBinomial.checkCalibration(xCount, checking, run).figure().savePng(figures.resolve("calibration_negative_binomial.png"), 600, 450);
```

```text
      test  statistic df      p_value   n
1 location  -4.568419 NA 4.914175e-06 400
2   spread  18.590045 NA 3.868561e-77 400
3 skewness  -2.962469 NA 3.051826e-03 400
4  omnibus 375.236431  3 5.113164e-81 400
5 coverage  12.860390  3 4.948457e-03 400

share of the responses in the 90% prediction interval, by the size of the prediction:
 from    to   n coverage lower upper
 1.29  2.83 100     0.62 0.522 0.709
 2.84  4.13 100     0.69 0.594 0.772
 4.14  5.87 100     0.52 0.423 0.615
 5.90 26.21 100     0.46 0.366 0.557
```

The large positive `spread` says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has $p = 0.90$, and the 95% intervals contain 94%.

![Calibration of the Poisson model](vignette-figures/calibration_poisson.png) ![Calibration of the negative binomial
model](vignette-figures/calibration_negative_binomial.png)

In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The last panel has the share of the responses in the 90% interval for each group of predictions, which should be near 90% in
all of them. The Poisson model's intervals are too narrow at every level.

Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one $\sigma^2$ are when the noise changes with a predictor. `coverage` finds this where the noise changes with the size of the prediction;
the tests of *Constant variance* look for it in the predictors too. In a small simulation in R (60 data sets of 300 rows per model;
`calibration/model_diagnostics/` in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5% level and found
overdispersed counts always.

### Simulated against observed responses

A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, `checkPosteriorPredictive` gives:

<!-- R: 1969 -->
```java
System.out.print(poisson.checkPosteriorPredictive(xCount, checking, run));
```

```text
    statistic  observed      mean     lower     upper p_value num_draws
1 share_zeros  0.192500  0.048510  0.027500  0.070000   0.000      1000
2    variance 33.962249 17.657941 13.679826 22.223800   0.000      1000
3    skewness  2.358803  2.513833  1.697597  3.802644   0.878      1000
4         max 42.000000 34.873000 24.000000 50.000000   0.332      1000
```

The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
(smallest $p$-value 0.79). `statistics` takes other choices, also a function of yours. By default the simulated responses are in sample, since
out-of-fold ones, which need `kFolds` fits, found the same faults about equally often in the simulation.

To choose between models that differ in their noise, `logPredictiveDensity` adds up the logarithms of the densities that the models of the other folds
give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:

<!-- R: 1989 -->
```java
List<CheckTable> densities = Stream.of(poisson, negativeBinomial).map(m -> m.logPredictiveDensity(xCount, checking, run).table()).toList();
List<String> logDensity = Tests.column(densities.stream().mapToDouble(t -> t.numbers("log_density")[0]));
List<String> densitySe = Tests.column(densities.stream().mapToDouble(t -> t.numbers("se")[0]));
List<String> meanDensity = Tests.column(densities.stream().mapToDouble(t -> t.numbers("mean")[0]));
System.out.printf("%17s %11s %8s %9s %3s%n", "", "log_density", "se", "mean", "n");
for (int i = 0; i < 2; i++) {
    System.out.printf("%17s %11s %8s %9s %3.0f%n", List.of("poisson", "negative_binomial").get(i), logDensity.get(i), densitySe.get(i), meanDensity.get(i),
            densities.get(i).numbers("n")[0]);
}
```

```text
                  log_density       se      mean   n
          poisson   -1447.268 60.90164 -3.618170 400
negative_binomial   -1058.751 21.03030 -2.646878 400
```

The same seed gives both models the same folds, so the two can be compared row by row: `pointwise()` of a result has the log density of every one. The
negative binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling
(Vehtari, Gelman and Gabry 2017), whose weights can be unstable for models as flexible as BART.

### Where the model is wrong

A model can be calibrated on the whole and still predict too low in one part of the data. `checkSystematicErrorRegions` fits a small tree to the
held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
same tree is fitted to the errors with random signs. For the automobile data no region stands out (all $p \geq 0.865$). In the next example, the model
is given only one of three predictors. The response, in `data/error_regions.csv` (500 rows drawn by R with `set.seed(1)`), is $2 x_1$ plus 3 where
$x_2 > 0.8$ and $x_3 > 0.7$, plus standard normal noise:

<!-- R: 2011 -->
```java
Frame regionData = Frame.read(data.resolve("error_regions.csv"));
DataTable xRegion = regionData.without("x2", "x3", "y").table(); // x1 alone
BartModel withoutX2X3 = Bart.bartMachine(xRegion, Response.numeric(regionData.numbers("y")), BartOptions.builder().seed(1).build(), run);
CheckOptions searching = CheckOptions.builder().searchIn(regionData.without("y").table()).seed(1).build();
CheckTable regions = withoutX2X3.checkSystematicErrorRegions(xRegion, searching, run).table();
List<String> meanError = Tests.column(Arrays.stream(regions.numbers("mean_error"))), pValue = Tests.column(Arrays.stream(regions.numbers("p_value")));
System.out.printf("%27s %3s %10s %7s%n", "region", "n", "mean_error", "p_value");
for (int i = 0; i < regions.rows(); i++) {
    System.out.printf("%27s %3.0f %10s %7s%n", regions.texts("region").get(i), regions.numbers("n")[i], meanError.get(i), pValue.get(i));
}
```

```text
                     region   n mean_error p_value
  x2 > 0.7776 & x3 > 0.6982  29  2.7422578   0.005
x2 <= 0.7776 & x3 <= 0.8824 345 -0.2106883   0.145
 x2 <= 0.7776 & x3 > 0.8824  43  0.2661251   0.970
 x2 > 0.7776 & x3 <= 0.6982  83 -0.1460732   1.000
```

The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. `checkCalibration` finds nothing wrong with
this model (omnibus $p = 0.33$): its $\sigma^2$ takes in what the mean leaves out. `searchIn` is what finds the region, as the errors do not depend on
the model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors that are symmetric
about 0. For others it is approximate: with a right model, the smallest $p$-value was below 0.05 in 13% of the simulated data sets for a binary response and
in 10% for negative binomial counts, so for these take the regions as a hint.

### New rows far from the training data

Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
is an extrapolation. `checkExtrapolation` computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:

<!-- R: 2042 -->
```java
Frame newCars = xFrame.rows(0, 3);
System.arraycopy(new String[] {"100", "200", "600"}, 0, newCars.texts("horsepower"), 0, 3);
System.arraycopy(new String[] {"66", "66", "90"}, 0, newCars.texts("width"), 0, 3);
System.out.print(bartMachineCv.checkExtrapolation(x, newCars.table(), true, run));
```

```text
  dissimilarity flagged nearest           outside
1    0.02560638   FALSE       1                  
2    0.67449839   FALSE       2                  
3    3.98780650    TRUE      77 width, horsepower
```

The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
narrow its interval. The text counts the training rows from 1, as R does; the table of the result counts them from 0.

# Understanding a model

This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
depend on them.

## Variable importance

Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it; `getVarPropsOverChain()` gives them for one model. It varies from model to model, so R's
`investigate_var_importance` averages it over 20 models (here with 20 trees each and the other settings of the cross-validated model).
`Bart.investigateVarImportance` builds those models, and `Plots.investigateVarImportance` draws the averages with 95% confidence intervals:

```java
VariableImportance importance = Bart.investigateVarImportance(x, Response.numeric(y), cvOptions, 20, run);
Plots.investigateVarImportance(importance, 0).savePng(figures.resolve("variable_importance.png"), 1000, 500);
```

![Inclusion proportions](vignette-figures/variable_importance.png)

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule, a predictor that a tree splits on many times (to fit a nonlinear effect, say) counts
once:

<!-- R: 2104 -->
```java
VariableImportance byTrees = Bart.investigateVarImportance(x, Response.numeric(y), cvOptions, 5, CountType.TREES, run);
double[] meanByTrees = byTrees.mean();
IntStream.range(0, meanByTrees.length).boxed().sorted((a, b) -> Double.compare(meanByTrees[b], meanByTrees[a])).limit(5)
        .forEach(j -> System.out.print(byTrees.featureNames().get(j) + " " + Report.round(meanByTrees[j], 3) + "  "));
System.out.println();
```

```text
horsepower 0.089  curb_weight 0.089  width 0.074  city_mpg 0.067  length 0.061  
```


`getVarCountsOverChain()` gives the number of splits on each feature in each posterior draw, and `getVarPropsOverChain()` their shares.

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

`Bart.covImportanceTest` takes the names of the columns to permute, none for the test of all covariates; a factor is permuted as one column, with all
its indicators, and the models of the null samples are built in parallel:

<!-- R: 2214 -->
```java
List<List<String>> covariateSets = List.of(List.of("width"), List.of("body_style"), List.of("width", "curb_weight", "city_mpg", "length",
        "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"), List.of());
List<String> titles = List.of("width", "body_style", "top_10", "omnibus");
for (int t = 0; t < covariateSets.size(); t++) {
    PermutationTest covTest = Bart.covImportanceTest(x, Response.numeric(y), cvOptions, covariateSets.get(t), 100, run);
    System.out.println(titles.get(t) + ": p = " + Report.signif(covTest.pValue(), 7));
    Plots.covImportanceTest(covTest, false, x.rows(), "bartMachine test for importance of " + titles.get(t))
            .savePng(figures.resolve("cov_test_" + titles.get(t) + ".png"), 600, 450);
}
```

```text
width: p = 0.980198
body_style: p = 0.5346535
top_10: p = 0.02970297
omnibus: p = 0.00990099
```

`body_style` is a factor: its indicators are permuted together. Neither `width` ($p = 0.98$) nor `body_style` ($p = 0.53$) has a significant effect at
the 5% level, and the ten most split-on variables together have an effect ($p = 0.03$), but not a strong one, although they clearly matter. Permuting
`width` leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. The other reason is the test statistic, the *in-sample*
pseudo-$R^2$: a model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other
predictors, can even give the trees more ways to fit the training data. A large $p$ value is therefore no proof that a variable is useless. The test
of all covariates is extremely significant ($p < 0.01$), as it should be. The plots show the null samples and, as a blue line, the model:

![width](vignette-figures/cov_test_width.png) ![body_style](vignette-figures/cov_test_body_style.png) ![The 10 most split-on
variables](vignette-figures/cov_test_top_10.png) ![All covariates](vignette-figures/cov_test_omnibus.png)


R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more (the sequential $p$ value of Besag and Clifford
1991); without an effect this saves most of the time. So can `Bart.covImportanceTest` with `stopAlpha`. The tests above build all the null models, as
R's vignette does.

These tests are roughly analogous to those of least squares: that of one variable to the $t$-test, that of a set to the partial $F$-test, and that of
all covariates to the omnibus $F$-test, without the constraint of linearity. With the ten variables permuted, the median pseudo-$R^2$ is still 0.97,
against 0.98 without. Their importance is much clearer out of sample, where permuting them raises the RMSE of 10-fold cross-validation by 38% (from
0.122 to 0.169). A $p$ value near 1, as for `width`, is no error: a permuted column is unrelated to the other predictors and so can give the trees
more ways to fit the training data than a predictor that repeats what others say.

### Is a linear model enough?

The package can also check an assumption of the *linear* model: that the response is a linear function of the predictors. `Bart.linearityTest`, R's
`linearity_test`, fits a linear model, builds a model of its residuals and runs the test of all covariates of *Does a variable matter?* on that model:
if the residuals can be predicted from the predictors, the relationship is not linear.

<!-- R: 2290 -->
```java
PermutationTest linearity = Bart.linearityTest(x, y, BartOptions.builder().numChains(4).seed(1).build(), 100, Double.NaN, run);
System.out.println("p_val = " + Report.signif(linearity.pValue(), 7));
```

```text
p_val = 0.00990099
```

None of the 100 models built on permuted residuals predicted them as well as the model built on the actual residuals, which gives the smallest $p$
value possible with 100 permutations, $1/101 < 0.01$. So a linear model misses part of the relationship between the automobile features and the log
price.

## Partial dependence

How does $x_j$ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

$$f_j(x_j) = \mathbb{E}_{\mathbf{x}_{-j}}\left[f(x_j, \mathbf{x}_{-j})\right]$$

is estimated by $\hat{f}_j(x_j) = \frac{1}{n} \sum_{i=1}^n \hat{f}(x_j, \mathbf{x}_{-j,i})$, the average prediction over the training data with $x_j$
set to a value. As BART has a posterior distribution, each draw gives such an average, and their quantiles are credible bands. R's `pd_plot` evaluates
it at the 5th, 10th, 20th, ..., 90th and 95th percentiles of the predictor, which `Quantiles.of` computes as R's `quantile` does:

<!-- helper -->
```java
double[] levels = {0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95};
class Quantiles {
    /** R's quantile(), type 7, without repeated values */
    static double[] of(double[] v, double[] probabilities) {
        double[] s = Arrays.stream(v).filter(d -> !Double.isNaN(d)).sorted().toArray();
        return Arrays.stream(probabilities).map(p -> {
            double h = (s.length - 1) * p;
            int lo = (int) Math.floor(h);
            return lo + 1 < s.length ? s[lo] + (h - lo) * (s[lo + 1] - s[lo]) : s[lo];
        }).distinct().toArray();
    }
}
```

```java
for (String feature : List.of("horsepower", "stroke")) {
    double[] at = Quantiles.of(xFrame.numbers(feature), levels);
    PartialDependence pd = bartMachineCv.pdPlot(x, feature, at);
    pd.figure().savePng(figures.resolve("pd_" + feature + ".png"), 600, 450);
    double[] average = pd.averages().rowMeans();
    System.out.printf("%s from %s to %s: price from $%,.0f to $%,.0f%n", feature, Report.round(at[0], 2), Report.round(at[at.length - 1], 2),
            Math.exp(average[0]), Math.exp(average[average.length - 1]));
}
```

```text
horsepower from 61.9 to 160: price from $9,394 to $11,577
stroke from 2.64 to 3.58: price from $10,799 to $10,217
```

![Partial dependence on horsepower](vignette-figures/pd_horsepower.png) ![Partial dependence on stroke](vignette-figures/pd_stroke.png)

Over most of the range of `horsepower`, the price is predicted to increase by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. `stroke` seemed relatively unimportant, and its partial dependence is small,
yet nonlinear.

The averages of every draw are the rows of `pd` (a row per value and a column per draw), for plots of your own.

## Drawing the trees

The sections above summarize a model over all its trees. The trees themselves can be drawn: with `printTreeIllustrations`, a fit draws, after the
model is built, the trees of every posterior sample side by side into a PNG file in the working directory: `BART_sample_00001.png`,
`BART_sample_00002.png`, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
and four posterior samples:

```java
Bart.bartMachine(x, Response.numeric(y), BartOptions.builder().numTrees(3).numSamples(4).numChains(1).seed(10).build(), run.withPrintTreeIllustrations(true)).close();
List<Path> pictures;
try (var files = Files.newDirectoryStream(Path.of(""), "BART_sample_*.png")) {
    pictures = StreamSupport.stream(files.spliterator(), false).sorted().toList();
}
System.out.println(pictures);
Files.move(pictures.get(0), figures.resolve("tree_illustrations.png"), StandardCopyOption.REPLACE_EXISTING);
for (Path picture : pictures.subList(1, pictures.size())) {
    Files.delete(picture);
}
```

```text
[BART_sample_00001.png, BART_sample_00002.png, BART_sample_00003.png, BART_sample_00004.png]
```

![The trees of the first posterior sample](vignette-figures/tree_illustrations.png)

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

bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): a splitting rule
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. With `missingIndicators(true)`, indicators
of the missing values are added to the predictors. A model of all 201 automobiles:

```java
Frame automobileAll = Frame.read(data.resolve("automobile.csv"));
double[] yAll = automobileAll.numbers("log_price");
Frame xAllFrame = automobileAll.without("log_price");
DataTable xAll = xAllFrame.table();
BartModel bartMachineMissing = Bart.bartMachine(xAll, Response.numeric(yAll),
        BartOptions.builder().seed(1).useMissingData(true).missingIndicators(true).build(), run);
```

<!-- R: 2470 -->
```java
System.out.print(bartMachineMissing.summary());
```

```text
bartMachine v2.4.0 for regression

Missing data feature ON
training data size: n = 201 and p = 50 
built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 0.016 
avg sigsq estimate after burn-in: 0.00879 
split R-hat for f(x), largest of 50 training rows: 1.524 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
sampling error of the mean prediction: 0.00071 of the variance of y (4 chains) 

in-sample statistics:
 L1 = 10.9 
 L2 = 0.95 
 rmse = 0.07 
 Pseudo-Rsq = 0.9811
p-val for shapiro-wilk test of normality of residuals: 0.22953 
p-val for zero-mean noise: 0.94426 

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

The model has the 41 rows with missing values, and $p$ rose from 41 to 50. (For the least-squares estimate of $\sigma^2$ in the summary, a missing
value is replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

```java
List<String> added = new ArrayList<>(bartMachineMissing.featureNames());
added.removeAll(bartMachine.featureNames());
System.out.println(added);
```

```text
[engine_location_rear, engine_type_rotor, fuel_system_4bbl, fuel_system_spfi, M_normalized_losses, M_bore, M_stroke, M_horsepower, M_peak_rpm]
```

The first two are levels of `engine_location` and `engine_type` that occur only in the rows with missing values, the next two levels of `fuel_system`,
and the last five indicate missing values of the five predictors that have them.

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

<!-- R: 2537 -->
```java
BartModel bartMachineMissing2 = Bart.bartMachine(xAll, Response.numeric(yAll), BartOptions.builder().numChains(4).seed(1).useMissingData(true).build(),
        run);
Frame xStar = xAllFrame.rows(19);
Intervals before = bartMachineMissing2.calcCredibleIntervals(xStar.table(), 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(before.lower()[0], 2) + " " + Report.round(before.upper()[0], 2));
```

```text
ci_lower ci_upper
8.62 8.9
```

<!-- R: 2545 -->
```java
Intervals after = bartMachineMissing2.calcCredibleIntervals(xStar.withMissing("curb_weight", "symboling").table(), 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(after.lower()[0], 2) + " " + Report.round(after.upper()[0], 2));
```

```text
ci_lower ci_upper
8.61 9.31
```

To impute missing values instead, do so before fitting.

## Selecting variables

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the $1 - \alpha$ quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the null
proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. The models on permuted responses have one chain, as in R:

<!-- R: 2575 2585 2591 -->
```java
VariableSelection vs = Bart.varSelectionByPermute(xAll, Response.numeric(yAll), BartOptions.builder().numChains(1).seed(1).useMissingData(true).build(),
        new SelectionOptions(10, 100, 20, 0.05), run);
Plots.varSelectionByPermute(vs, 0).savePng(figures.resolve("variable_selection.png"), 1000, 800);
Comparator<String> byInclusion = Comparator.comparingDouble(f -> -vs.inclusion()[vs.featureNames().indexOf(f)]);
System.out.println("local:      " + vs.local().stream().sorted(byInclusion).toList());
System.out.println("global max: " + vs.globalMax().stream().sorted(byInclusion).toList());
System.out.println("global SE:  " + vs.globalSe().stream().sorted(byInclusion).toList());
```

```text
local:      [horsepower, curb_weight, city_mpg, wheel_base, width, body_style_convertible, engine_type_ohc, engine_type_l]
global max: [horsepower, curb_weight]
global SE:  [horsepower, body_style_convertible]
```

The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules:

![Variable selection](vignette-figures/variable_selection.png)

In the top panel, a predictor is selected by the local rule (a solid dot) if its inclusion proportion exceeds the green line, a threshold from its own
permutation distribution, and not (an open dot) otherwise. In the bottom panel, the red line is the cutoff of the global max rule and the blue lines
those of the global SE rule: a solid dot passes the first, an asterisk only the second, and an open dot neither.

How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
(`calibration/inference/var_selection_study.R`, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to $\alpha$ in every setting. This is a property of the rules, not of their
implementation (the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection,
which costs power for weak effects, so the local rule is the one to use when weak effects matter. Not selected does not mean unimportant: a few strong
predictors take most of the splits and push the others below the cutoffs, however much these matter. To ask whether a predictor matters, use the test
of *Does a variable matter?*.

Which rule is best depends on how sparse the problem is, which is usually unknown. `Bart.varSelectionByPermuteCv` (R's `var_selection_by_permute_cv`)
chooses the rule by cross-validation on the out-of-sample RMSE (for classification, the number of misclassifications): in each of 5 folds, every rule
selects predictors without the rows of the fold, and a model of 50 trees of those predictors predicts these rows. The best rule then selects from all
rows:

<!-- R: 2638 -->
```java
VariableSelectionCv vsCv = Bart.varSelectionByPermuteCv(xAll, Response.numeric(yAll), BartOptions.builder().numChains(4).seed(1).useMissingData(true).build(),
        SelectionCvOptions.defaults(), run);
System.out.println("best method: " + vsCv.bestMethod().name().toLowerCase());
System.out.println("important variables: " + String.join(" ", vsCv.importantVars()));
```

```text
best method: local
important variables: body_style_convertible curb_weight engine_type_ohc fuel_system_mpfi horsepower length peak_rpm width
```

On these data the best approach, as defined by the out-of-sample error, is the local rule. The models on permuted responses are built in parallel and
use the settings of the model and its prior on $\sigma^2$; with a seed, the selection is reproducible.

# Priors and interactions

This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.

## Informed prior information on covariates

Prior information about the predictors can be given as weights, which the engine normalizes into probabilities: covariates believed to matter are then
proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,

$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{7}$$

with 5 predictors that matter and 95 that do not, and $\sigma = 1$: 500 observations for training and 500 for testing (drawn by R with
`set.seed(11)`). We give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

<!-- R: 2731 -->
```java
Frame informedTrain = Frame.read(data.resolve("friedman_informed_train.csv")), informedTest = Frame.read(data.resolve("friedman_informed_test.csv"));
DataTable xInf = informedTrain.without("y").table(), xInfTest = informedTest.without("y").table();
double[] yInf = informedTrain.numbers("y"), yInfTest = informedTest.numbers("y");
double[] prior = IntStream.range(0, 100).mapToDouble(j -> j < 5 ? 10 : 1).toArray();
BartModel bartMachineDefault = Bart.bartMachine(xInf, Response.numeric(yInf), BartOptions.builder().numChains(4).sparse(false).seed(1).build(), run);
BartModel bartMachineInformed = Bart.bartMachine(xInf, Response.numeric(yInf),
        BartOptions.builder().numChains(4).covPriorVec(prior).sparse(false).seed(1).build(), run);
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineDefault.predict(xInfTest))[2], 7));
```

```text
1.570589
```

<!-- R: 2740 -->
```java
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineInformed.predict(xInfTest))[2], 7));
```

```text
1.247462
```

Both models turn off the sparse prior, which is on by default since bartMachine 2.3.0, so that the weights are the only prior information. A correctly
informed prior improves the predictions substantially. Which predictors matter is often unknown; with `sparse(true)` the weights are parameters with
the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given as above are then
their prior means:

<!-- R: 2758 -->
```java
BartModel bartMachineSparse = Bart.bartMachine(xInf, Response.numeric(yInf), BartOptions.builder().numChains(4).seed(1).sparse(true).build(), run);
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineSparse.predict(xInfTest))[2], 7));
```

```text
1.230399
```

The posterior means of the weights, which `splitProbabilities` gives (R's `bart_machine_sparse$fit$split_probs`), single out the five predictors that
matter:

<!-- R: 2765 -->
```java
double[] splitWeights = bartMachineSparse.splitProbabilities();
List<Integer> byWeight = IntStream.range(0, splitWeights.length).boxed().sorted((a, b) -> Double.compare(splitWeights[b], splitWeights[a])).limit(7).toList();
System.out.println(byWeight.stream().map(j -> bartMachineSparse.featureNames().get(j)).collect(Collectors.joining(" ")));
System.out.println(byWeight.stream().map(j -> Report.round(splitWeights[j], 3)).collect(Collectors.joining(" ")));
```

```text
X1 X2 X4 X3 X5 X14 X7
0.284 0.253 0.158 0.142 0.089 0.007 0.007
```

By default the weights of the indicators of a factor's levels are divided by the number of levels, so that a factor has the weight of a numeric
column. With `factorOrders(30)`, every factor with more than two levels is represented by 30 numeric predictors instead, each with the levels in a
random order, so that a split separates two random sets of levels, as in flexBART (Deshpande 2025).

In our experiments the sparse prior lowered the RMSE by a third when 5 of 200 predictors matter, and did no harm when all do. A split on an indicator
separates one level of a factor from all others, which is slow when there are many levels that behave alike; in simulations with 200 levels
`factorOrders(30)` lowered the RMSE by about 40%.

## Interaction effect detection

Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on $x_j$ we count the rules on
$x_k$ below it, adding the counts of $(j, k)$ and $(k, j)$. Summed over the trees and the posterior draws, and averaged over 25 models of 20 trees
(`Bart.interactionInvestigator`, R's `interaction_investigator`), they show which interactions the model uses. On the Friedman function with 10
covariates (500 observations, drawn by R with `set.seed(12)`):

```java
Frame interTrain = Frame.read(data.resolve("friedman_interactions_train.csv"));
DataTable xIt = interTrain.without("y").table();
double[] yIt = interTrain.numbers("y");
BartOptions itOptions = BartOptions.builder().numChains(4).seed(1).build();
BartModel bartMachineIt = Bart.bartMachine(xIt, Response.numeric(yIt), itOptions, run);
Interactions interactions = Bart.interactionInvestigator(xIt, Response.numeric(yIt), itOptions, 25, run);
Plots.interactionInvestigator(interactions, 10).savePng(figures.resolve("interactions.png"), 1000, 500);
```

![The ten most important interactions](vignette-figures/interactions.png)

The interaction between $x_1$ and $x_2$ is by far the most important one: the model finds the single true interaction, $\sin(\pi x_1 x_2)$. Which of
these interactions are *significant* is not addressed here.

Damien, Dellaportas, Polson and Stephens (2013) first considered two variables to interact if both appeared in a tree; here they must appear on one
downward path. A variable may interact with itself, for instance when the trees fit a linear effect.

## Interaction constraints

`interactionConstraints` restricts which predictors may interact: a list of groups of columns (by name; a factor stands for all its indicators). Below
splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are
unconstrained. A group of one predictor makes its effect additive. In the Friedman function only $x_1$ and $x_2$ interact, so we allow that
interaction alone, and compare with the default model on 1,000 test observations:

<!-- R: 2880 -->
```java
Frame interTest = Frame.read(data.resolve("friedman_interactions_test.csv"));
DataTable xItTest = interTest.without("y").table();
double[] yItTest = interTest.numbers("y");
BartModel bartMachineConstrained = Bart.bartMachine(xIt, Response.numeric(yIt), itOptions.toBuilder()
        .interactionConstraints(List.of(List.of("X1", "X2"), List.of("X3"), List.of("X4"), List.of("X5"))).build(), run);
System.out.println(Report.signif(Report.errors(yItTest, bartMachineIt.predict(xItTest))[2], 7));
```

```text
1.218388
```

<!-- R: 2891 -->
```java
System.out.println(Report.signif(Report.errors(yItTest, bartMachineConstrained.predict(xItTest))[2], 7));
```

```text
1.181743
```

The noise predictors $x_6, \ldots, x_{10}$ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed
prior does.

A predictor may appear in several groups, and a factor stands for all of its indicators. A group for every predictor alone gives a generalized
additive model, $\sum_j f_j(x_j)$.

## Split values from a grid

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With `numCuts` it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

<!-- R: 2917 -->
```java
Frame heavyTrain = Frame.read(data.resolve("heavy_tailed_train.csv")), heavyTest = Frame.read(data.resolve("heavy_tailed_test.csv"));
DataTable xHeavy = heavyTrain.without("y").table(), xHeavyTest = heavyTest.without("y").table();
double[] yHeavy = heavyTrain.numbers("y"), yHeavyTest = heavyTest.numbers("y");
BartModel bartMachineHeavy = Bart.bartMachine(xHeavy, Response.numeric(yHeavy), BartOptions.builder().numChains(4).seed(2).build(), run);
BartModel bartMachineGrid = Bart.bartMachine(xHeavy, Response.numeric(yHeavy), BartOptions.builder().numChains(4).seed(2).numCuts(100).build(), run);
System.out.println(Report.signif(Report.errors(yHeavyTest, bartMachineHeavy.predict(xHeavyTest))[2], 7));
```

```text
42.26121
```

<!-- R: 2933 -->
```java
System.out.println(Report.signif(Report.errors(yHeavyTest, bartMachineGrid.predict(xHeavyTest))[2], 7));
```

```text
36.35189
```

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
4% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

The grid lowered the average RMSE of these 20 data sets by 23%. Many other implementations of BART use such a grid, usually with 100 cuts. It has few
cuts where the values are dense and many among the extreme values.

# Extensions of the model

This section extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses, noise whose variance
depends on the predictors, a transformed response, quantiles, errors of any shape and counts; and several models can be averaged.

## A linear part and random intercepts

The model can have a linear part and random intercepts beside the sum of trees, as stan4bart (Dorie et al. 2022) does with Stan:
$Y = X_{\text{lin}}\beta + b_g + f(\mathbf{x}) + \varepsilon$, with $\beta \sim N(0, \mathbf{I})$ on standardized covariates, $b_g \sim N(0, \tau^2)$
and a half-Cauchy prior on $\tau$. This prior is new in version 2.4.0. The inverse gamma prior of $\tau^2$ that version 2.3.0 had kept $\tau^2$ too
large: in simulations with 20 groups its 95% interval held the true value in about 78% of the data sets, now in 92 to 97%. With many small groups that
differ little $\tau^2$ mixes slowly, so look at its effective sample size (`bartMachineConvergenceDiagnostics()` reports it) before you use its
interval.

Each iteration adds conjugate Gibbs steps after the trees, so no Stan is needed. The columns named in `linearCovariates` and `randomIntercepts` are
then not predictors of the trees, which keeps $\beta$ identified. Predictions, credible and prediction intervals include both parts; a group that is
not in the training data gets the intercept 0, and its prediction interval the extra variance $\tau^2$. Here `x1` is linear and `g` has eight groups
(300 rows drawn by R with `set.seed(1)`; `getLinearPart` gives the draws of both parts):

<!-- helper -->
```java
/** Numbers printed as R prints round(data.frame(...), digits), after the names of the rows, if there are any */
class Rounded {
    static void print(int digits, List<String> names, List<String> rowNames, double[]... columns) {
        String indent = rowNames.isEmpty() ? "" : " ".repeat(16);
        System.out.println(indent + names.stream().map(n -> String.format("%11s", n)).collect(Collectors.joining()));
        for (int i = 0; i < columns[0].length; i++) {
            StringBuilder line = new StringBuilder(rowNames.isEmpty() ? "" : String.format("%-16s", rowNames.get(i)));
            for (double[] column : columns) {
                line.append(String.format("%11s", Report.round(column[i], digits)));
            }
            System.out.println(line);
        }
    }
    static String vector(int digits, double... values) {
        return Arrays.stream(values).mapToObj(v -> Report.round(v, digits)).collect(Collectors.joining(" "));
    }
    /** The share of the rows for which a condition holds */
    static double share(int[] rows, IntPredicate holds) {
        return (double) Arrays.stream(rows).filter(holds).count() / rows.length;
    }
    static double correlation(double[] a, double[] b) {
        double meanA = Arrays.stream(a).average().orElseThrow(), meanB = Arrays.stream(b).average().orElseThrow(), ab = 0, aa = 0, bb = 0;
        for (int i = 0; i < a.length; i++) {
            ab += (a[i] - meanA) * (b[i] - meanB);
            aa += (a[i] - meanA) * (a[i] - meanA);
            bb += (b[i] - meanB) * (b[i] - meanB);
        }
        return ab / Math.sqrt(aa * bb);
    }
}
IntFunction<BartOptions> oneChain = seed -> BartOptions.builder().numChains(1).seed(seed).build();
```

<!-- R: 2970 -->
```java
Frame clinics = Frame.read(data.resolve("random_intercepts.csv"));
ExtendedOptions linearAndIntercepts = ExtendedOptions.builder().linearCovariates("x1").randomIntercepts("g").build();
ExtendedModel mixed = Bart.bartMachineExtended(clinics.without("y").table(), Response.numeric(clinics.numbers("y")), oneChain.apply(1), linearAndIntercepts, run);
Results linearPart = mixed.getLinearPart();
System.out.println(Rounded.vector(6, Quantiles.of(linearPart.get("beta"), new double[] {0.025, 0.5, 0.975})));
```

```text
2.82231 2.975146 3.119302
```

<!-- R: 2987 -->
```java
double[] trueIntercepts = Frame.read(data.resolve("random_intercepts_groups.csv")).numbers("intercept");
System.out.println(Rounded.vector(3, Rounded.correlation(trueIntercepts, linearPart.matrix("random_intercepts").columnMeans())));
```

```text
1
```

The true slope is 3, and the second number is the correlation of the estimated with the true intercepts. The same works for classification, where the
linear part is on the probit scale and the latent variables of the probit model carry it.

## Censored responses

For an accelerated failure time model, give the logarithms of the survival or censoring times as the response and the right-censored rows in
`censored`; `yUpper` instead gives interval censoring. In every iteration the sampler draws each censored response from its normal distribution
truncated to the interval in which it is known to lie, before the trees are updated, as classification draws its latent variables. Predictions are of
the uncensored response. Ignoring the censoring biases the fit downward (35% of the 400 rows here are censored; the true values are 1.2, 2.0 and 2.8):

<!-- R: 3010 -->
```java
Frame timesData = Frame.read(data.resolve("censored.csv"));
DataTable xTimes = timesData.without("y", "censored").table();
Response logTimes = Response.numeric(timesData.numbers("y"));
double[] isCensored = timesData.numbers("censored");
boolean[] censored = new boolean[isCensored.length];
for (int i = 0; i < censored.length; i++) {
    censored[i] = isCensored[i] == 1;
}
ExtendedModel aft = Bart.bartMachineExtended(xTimes, logTimes, oneChain.apply(2), ExtendedOptions.builder().censored(censored).build(), run);
BartModel naive = Bart.bartMachine(xTimes, logTimes, oneChain.apply(2), run);
DataTable threeRows = DataTable.builder().numbers("x1", new double[] {0.1, 0.5, 0.9}).numbers("x2", new double[] {0.5, 0.5, 0.5}).build();
System.out.println("aft   " + Rounded.vector(2, aft.predict(threeRows, 0.95, false, run).get("mean")));
System.out.println("naive " + Rounded.vector(2, naive.predict(threeRows)));
```

```text
aft   1.11 2.03 2.8
naive 1.12 1.85 2.29
```

`bartMachineAftSurvival` gives the survival curves of such a model with the summaries of *Survival times*. In every posterior draw the log-time is
normal with the draw's mean $f(\mathbf{x})$ and standard deviation $\sigma$, so $S(t \mid \mathbf{x})$ is the mean over the draws of
$1 - \Phi((\log t - f(\mathbf{x}))/\sigma)$, the median survival time of a draw is $\exp(f(\mathbf{x}))$, and the restricted mean survival time is the
area under $S$ (computed by the trapezoid rule on the given times). The probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:

<!-- R: 3042 -->
```java
Results aftCurves = aft.bartMachineAftSurvival(threeRows, new double[] {5, 10, 20, 40}, true, Double.NaN, 0.95, false, run);
Matrix survivalAt = aftCurves.matrix("survival_mean");   // a row per time, a column per new row
for (int i = 0; i < 3; i++) {
    System.out.println(Rounded.vector(3, survivalAt.column(i)));
}
```

```text
0.058 0 0 0
0.907 0.192 0.001 0
1 0.94 0.273 0.003
```

and the median survival times with their intervals:

<!-- R: 3052 -->
```java
Rounded.print(6, List.of("estimate", "lower", "upper"), List.of(), aftCurves.get("median_estimate"), aftCurves.get("median_lower"), aftCurves.get("median_upper"));
```

```text
   estimate      lower      upper
   3.049146   2.490416   3.664041
   7.581713   6.354699   9.220342
  16.441463  13.348138  20.547744
```

The true median survival times are $\exp(1.2) = 3.3$, $\exp(2) = 7.4$ and $\exp(2.8) = 16.4$.

For survival times, *Survival times* below models the hazard in discrete time instead.

## Heteroskedastic BART

With `heteroskedastic(true)` the noise variance depends on $\mathbf{x}$: $s^2(\mathbf{x})$ is the prior estimate of $\sigma^2$ times the product of
the leaf values of a second forest of `numVarianceTrees` trees (50) with inverse gamma leaves (Pratola et al. 2020), whose prior is that of the
variance forest of stochtree. The mean forest's leaf updates and Metropolis-Hastings ratios then weight each row by $1/s^2(\mathbf{x})$, and the
variance forest is updated in the same iteration from the squared residuals, on the logarithmic scale. `variancePriorSd` sets how much the noise may
vary a priori. Prediction intervals use the $s^2(\mathbf{x})$ of each row, and `bartMachineGetSdPosterior` gives the posterior of $s(\mathbf{x})$. The
mean of its draws at three new rows:

<!-- R: 3082 -->
```java
Frame noisy = Frame.read(data.resolve("heteroskedastic.csv"));
ExtendedOptions growingNoise = ExtendedOptions.builder().heteroskedastic(true).build();
ExtendedModel noisyModel = Bart.bartMachineExtended(noisy.without("y").table(), Response.numeric(noisy.numbers("y")), oneChain.apply(4), growingNoise, run);
DataTable noisyRows = DataTable.builder().numbers("x1", new double[] {0.5, 0.5, 0.5}).numbers("x2", new double[] {0.1, 0.5, 0.9}).build();
System.out.println(Rounded.vector(2, noisyModel.bartMachineGetSdPosterior(noisyRows, run).rowMeans()));
```

```text
0.16 0.6 0.96
```

and the prediction intervals there:

<!-- R: 3095 -->
```java
Results ofNoisy = noisyModel.predict(noisyRows, 0.95, false, run);
Rounded.print(2, List.of("pi_lower", "pi_upper"), List.of(), ofNoisy.get("prediction_lower"), ofNoisy.get("prediction_upper"));
```

```text
   pi_lower   pi_upper
        1.5       2.73
       0.83       3.45
       0.16       4.13
```

The true standard deviations are 0.2, 0.6 and 1.0. The printed summary of such a model gives the smallest, the largest and the median of these
estimates over the training rows in place of an average $\sigma^2$; the noise of any row is what `bartMachineGetSdPosterior` gives.

When the noise grows with a predictor, a model with one $\sigma^2$ is wrong in two ways. Its prediction intervals have one width everywhere, too wide
where the noise is small and too narrow where it is large; and the noisiest rows pull its estimate of the mean as hard as the quietest ones. Here the
mean is linear, $5x_1 + 3x_2$, and the standard deviation is $0.05 + 2.5x_1^2$, growing with $x_1$; $x_3$ is noise:

```java
Frame growing = Frame.read(data.resolve("growing_noise_train.csv")), growingTest = Frame.read(data.resolve("growing_noise_test.csv"));
DataTable xGrowing = growing.without("y", "y_flat", "y_mult").table(), xGrowingTest = growingTest.without("y").table();
BartModel plain = Bart.bartMachine(xGrowing, Response.numeric(growing.numbers("y")), oneChain.apply(6), run);
ExtendedModel het = Bart.bartMachineExtended(xGrowing, Response.numeric(growing.numbers("y")), oneChain.apply(6), growingNoise, run);
```

The residual plot of the model with one $\sigma^2$ shows the problem at once: the residuals fan out as the fitted values grow, which they would not if
the noise had one variance.

```java
plain.checkAssumptionHomoskedasticity(xGrowing, HomoskedasticityOptions.defaults().withTests("white"), run).figure()
        .savePng(figures.resolve("heteroskedastic_residuals.png"), 600, 450);
```

![Residuals against fitted values of the model with one variance](vignette-figures/heteroskedastic_residuals.png)

The spread of the residuals grows with the fitted values, the sign that `heteroskedastic(true)` is needed. On new data, the heteroskedastic model
estimates the mean better, since it weights each row by $1/s^2(\mathbf{x})$ (the error is that of the posterior mean against the true mean, which a
simulation knows):

<!-- R: 3157 -->
```java
double[] x1Test = growingTest.numbers("x1"), x2Test = growingTest.numbers("x2"), yGrowingTest = growingTest.numbers("y");
double[] trueMean = IntStream.range(0, x1Test.length).mapToDouble(i -> 5 * x1Test[i] + 3 * x2Test[i]).toArray();
Results hetTest = het.predict(xGrowingTest, 0.95, false, run);
System.out.println("plain " + Report.round(Bart.regressionErrors(trueMean, plain.predict(xGrowingTest)).rmse(), 3)
        + ", heteroskedastic " + Report.round(Bart.regressionErrors(trueMean, hetTest.get("mean")).rmse(), 3));
```

```text
plain 0.504, heteroskedastic 0.302
```

and its 95% prediction intervals hold near 95% of new responses wherever they are, while those of the model with one $\sigma^2$ hold all of them where
the noise is low and 0.711 where it is high (the three groups of new rows have the lowest, the middle and the highest third of the standard
deviations):

<!-- R: 3172 -->
```java
double[] noise = Arrays.stream(x1Test).map(v -> 0.05 + 2.5 * v * v).toArray();
double[] cuts = Quantiles.of(noise, new double[] {1 / 3.0, 2 / 3.0});
int[][] thirds = IntStream.range(0, 3).mapToObj(t -> IntStream.range(0, noise.length)   // the rows with low, middle and high noise
        .filter(i -> Arrays.stream(cuts).filter(cut -> noise[i] > cut).count() == t).toArray()).toArray(int[][]::new);
Intervals plainEnds = plain.calcPredictionIntervals(xGrowingTest, 0.95);
Intervals hetEnds = new Intervals(hetTest.get("prediction_lower"), hetTest.get("prediction_upper"));
for (Intervals ends : List.of(plainEnds, hetEnds)) {
    double[] coverage = Arrays.stream(thirds).mapToDouble(third ->
            Rounded.share(third, i -> ends.lower()[i] <= yGrowingTest[i] && yGrowingTest[i] <= ends.upper()[i])).toArray();
    System.out.println((ends == plainEnds ? "plain:           low, middle, high " : "heteroskedastic: low, middle, high ") + Rounded.vector(3, coverage));
}
```

```text
plain:           low, middle, high 1 0.992 0.711
heteroskedastic: low, middle, high 0.946 0.973 0.906
```

**The tests on these data.** The three tests of `checkAssumptionHomoskedasticity` are described, with their error rates, in *Constant variance*. On
the data of the example, all three reject constant variance, the BART test with the smallest $p$-value that 50 permutations allow:

<!-- R: 3195 -->
```java
Tests.print(plain.checkAssumptionHomoskedasticity(xGrowing, HomoskedasticityOptions.defaults().withSeed(6), run));
```

```text
            test     statistic  df      p_value    n
   breusch_pagan    98.6986820   3 2.959951e-21  500
           white    74.8543705   2 5.566471e-17  500
            bart     0.5242429  NA 1.960784e-02  500
```

and with the same predictors and constant noise none does:

<!-- R: 3209 -->
```java
BartModel plainFlat = Bart.bartMachine(xGrowing, Response.numeric(growing.numbers("y_flat")), oneChain.apply(6), run);
Tests.print(plainFlat.checkAssumptionHomoskedasticity(xGrowing, HomoskedasticityOptions.defaults().withSeed(6), run));
```

```text
            test     statistic  df      p_value    n
   breusch_pagan     1.1065051   3    0.7755040  500
           white     2.0114700   2    0.3657757  500
            bart     0.1661536  NA    0.5098039  500
```

## Transforming the response

For a positive, right-skewed response whose spread grows with its mean there is a second remedy besides the variance forest: a model of $\log y$. If
the effects and the noise are multiplicative, $y = \exp(f(\mathbf{x}) + \varepsilon)$ with $\varepsilon \sim N(0, \sigma^2)$, the logarithm makes the
noise constant and often the mean simpler, which the variance forest cannot do. With `responseTransform(ResponseTransform.LOG)` the model is fitted to
$\log y$ and predicts on the scale of $y$:

```java
BartOptions ofLog = oneChain.apply(8).toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build();
ExtendedModel logFit = Bart.bartMachineExtended(xGrowing, Response.numeric(growing.numbers("y_mult")), ofLog, ExtendedOptions.defaults(), run);
Results ofLogFit = logFit.predict(xGrowingTest, 0.95, false, run);   // mean, and the ends prediction_lower and prediction_upper
```

`predict` gives the conditional mean of $y$, which is $\exp(f(\mathbf{x}) + \sigma^2 / 2)$, averaged over the posterior draws; the exponential of a
prediction of $\log y$ would only estimate the conditional median. `Bart.kFoldCv` takes the same option, and its errors are on the scale of $y$ too.
With `heteroskedastic(true)` as well, use `SummarizePosteriorVia.MEDIAN` in both functions (since version 2.4.0; `SummarizePosteriorVia.MODE` is the
third choice): the posterior mean of $\exp(f(\mathbf{x}) + s^2(\mathbf{x}) / 2)$ does not exist then, as the posterior of $s^2(\mathbf{x})$ has a
heavy tail, and a few extreme draws can make their average far too large. `unreliable_means`, in the results, says at how many rows they do, and with
`RunOptions.withVerbose` a warning says so.

The table compares the three models on two simulations in which the spread of $y$ grows with its mean. Where the effects are multiplicative, the model
of $\log y$ had the smallest error in all 20 data sets. Where the mean is additive on the scale of $y$, it had a larger error than the heteroskedastic
model in all 20.

| Data | Model | RMSE of the mean | Coverage of y | Width |
|---|---|---|---|---|
| multiplicative, `y = exp(0.7 * u(x) + e)` | one variance | 0.561 (0.020) | 89.2% | 2.81 |
| | heteroskedastic | 0.538 (0.010) | 89.4% | 2.59 |
| | model of log(y) | 0.308 (0.009) | 89.3% | 2.45 |
| additive, `y = g(x) + e` | one variance | 1.248 (0.023) | 89.6% | 12.89 |
| | heteroskedastic | 1.156 (0.016) | 89.3% | 12.54 |
| | model of log(y) | 1.582 (0.025) | 90.2% | 13.84 |

The RMSE is that of the estimated mean of $y$ against the true one (standard error in parentheses); the coverage and the mean width are those of the
90% prediction intervals, on the scale of $y$. The noise `e` has the standard deviation 0.5 in the first simulation and $0.25g(\mathbf{x})$ in the
second; $g$ is the Friedman function of 10 uniform predictors and $u = (g - 14.4) / 4.9$. These are means over 20 data sets with 1,000 rows and 1,000
test rows, default settings and one chain, run in R on the same engine.

The tests of constant variance cannot tell the two cases apart: Breusch-Pagan and White rejected for the model with one $\sigma^2$ in all 40 data
sets. Therefore try `heteroskedastic(true)` first, since it keeps the scale of $y$; for a positive, right-skewed response fit the model of $\log y$
too, and keep the one that predicts better out of sample, with both errors on the scale of $y$. For a response with zeros, *Responses with many zeros*
has a model of its own. With a model of $\log y$, variable importance, interactions and covariate tests are about $\log y$.

## Quantiles, errors of any shape and counts

The models so far describe the mean of a continuous response with normal noise. Three options, in Java since version 2.4.0, replace this part of the
model and keep the trees.

### Quantiles

With `quantile(p)` the trees model the $p$ quantile of the response instead of its mean (Kindo et al. 2016). The errors then have an asymmetric
Laplace distribution whose $p$ quantile is 0, which makes the fit minimize the check loss of quantile regression, and which is a mixture of normals
(Kozumi and Kobayashi 2011), so that the trees are updated as usual. Here the noise is skewed and its spread grows with `x1`:
$y = 4x_1 + (0.5 + x_1)E$ with $E$ exponential (500 rows drawn by R with `set.seed(11)`). The 0.05 and the 0.95 quantile at three new rows, each
beside the true one:

<!-- R: 3287 -->
```java
Frame skewed = Frame.read(data.resolve("skewed_train.csv")), fresh = Frame.read(data.resolve("skewed_test.csv"));
DataTable xSkew = skewed.without("y_skew", "y_exp").table(), xFresh = fresh.without("y_skew", "y_exp").table();
DoubleFunction<ExtendedModel> quantileFit = share -> Bart.bartMachineExtended(xSkew, Response.numeric(skewed.numbers("y_skew")),
        oneChain.apply(11).toBuilder().quantile(share).build(), ExtendedOptions.defaults(), run);
ExtendedModel q05 = quantileFit.apply(0.05), q95 = quantileFit.apply(0.95);
DoubleFunction<double[]> truth = share -> DoubleStream.of(0.1, 0.5, 0.9).map(v -> 4 * v - (0.5 + v) * Math.log(1 - share)).toArray();
Rounded.print(2, List.of("q05", "true_q05", "q95", "true_q95"), List.of(), q05.predict(threeRows, 0.95, false, run).get("mean"), truth.apply(0.05),
        q95.predict(threeRows, 0.95, false, run).get("mean"), truth.apply(0.95));
```

```text
        q05   true_q05        q95   true_q95
        0.5       0.43       2.25        2.2
       2.18       2.05       4.38          5
       3.92       3.67       6.77       7.79
```

The two predictions are the ends of a 90% interval for a new response. We check it on 5,000 new rows, by the shares of the responses below the lower
and above the upper one:

<!-- R: 3311 -->
```java
double[] ySkewFresh = fresh.numbers("y_skew");
double[] lowEnd = q05.predict(xFresh, 0.95, false, run).get("mean"), highEnd = q95.predict(xFresh, 0.95, false, run).get("mean");
int[] freshRows = IntStream.range(0, ySkewFresh.length).toArray();
System.out.println("below " + Report.round(Rounded.share(freshRows, i -> ySkewFresh[i] < lowEnd[i]), 3)
        + ", above " + Report.round(Rounded.share(freshRows, i -> ySkewFresh[i] > highEnd[i]), 3));
```

```text
below 0.087, above 0.079
```

About 8.7% of the responses are below the lower end and 7.9% above the upper one instead of 5%, so the interval contains 83% of them, not 90%. With
500 rows, two quantiles this far out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond
it, here the upper one, is uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a
device and not a model of the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise (`calibration/quantile_bart/` in the
repository) the 95% intervals of the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so
their predictions can cross. `Bart.kFoldCv` reports the check loss, by which settings can be compared; the default of $k$ is 5 for these models.

### Errors of any shape

If the shape of the noise is unknown but the same for all rows, `nonparametricErrors(true)` estimates it along with the trees, as a Dirichlet-process
mixture of normals (George et al. 2019). The noise may then be skewed, heavy-tailed or have several modes. `getErrorDensity` gives the estimated
density, for errors whose mean is 0. In this example the errors are exponential; the table has the true density at five errors, its estimate and a 95%
credible interval:

<!-- R: 3337 -->
```java
Response yExp = Response.numeric(skewed.numbers("y_exp"));
ExtendedModel anyShape = Bart.bartMachineExtended(xSkew, yExp, oneChain.apply(12).toBuilder().nonparametricErrors(true).build(), ExtendedOptions.defaults(), run);
double[] errorsAt = {-1.5, -0.75, 0, 1, 3};
Results density = anyShape.getErrorDensity(errorsAt, 0.95, run);
double[] trueDensity = Arrays.stream(errorsAt).map(e -> e >= -1 ? Math.exp(-(e + 1)) : 0).toArray();
Rounded.print(3, List.of("error", "truth", "estimate", "ci_lower", "ci_upper"), List.of(), errorsAt, trueDensity, density.get("density"),
        density.matrix("intervals").column(0), density.matrix("intervals").column(1));
```

```text
      error      truth   estimate   ci_lower   ci_upper
       -1.5          0      0.016      0.005       0.03
      -0.75      0.779      0.594      0.506      0.691
          0      0.368      0.404      0.308      0.512
          1      0.135      0.126      0.092      0.159
          3      0.018      0.019      0.011      0.027
```

We compare the prediction intervals with those of a model with normal errors, on 5,000 new rows: the shares of the responses below and above the
intervals:

<!-- R: 3355 -->
```java
BartModel normalErrors = Bart.bartMachine(xSkew, yExp, oneChain.apply(12), run);
Results ofShape = anyShape.predict(xFresh, 0.95, false, run);
Intervals shapeEnds = new Intervals(ofShape.get("prediction_lower"), ofShape.get("prediction_upper")), normalEnds = normalErrors.calcPredictionIntervals(xFresh, 0.95);
double[] yExpFresh = fresh.numbers("y_exp");
for (Intervals ends : List.of(shapeEnds, normalEnds)) {
    System.out.println((ends == shapeEnds ? "any shape: " : "normal:    ") + "below " + Report.round(Rounded.share(freshRows, i -> yExpFresh[i] < ends.lower()[i]), 3)
            + ", above " + Report.round(Rounded.share(freshRows, i -> yExpFresh[i] > ends.upper()[i]), 3));
}
```

```text
any shape: below 0.008, above 0.02
normal:    below 0, above 0.046
```

The estimate follows the skewed density, smoothed where the true one jumps from 0 to its peak at $-1$. The 95% prediction intervals of both models
contain about 95 to 97% of new responses, but those of the model with normal errors miss on one side only: they reach down to values that never occur
and are too short above. Prediction intervals are the quantiles of the mixture. If the noise also changes with the predictors, use `quantile(p)` or
`heteroskedastic(true)` instead: the options cannot be combined.

### Counts

`Bart.bartMachineCount` fits counts with log-linear trees (Murray 2021): the logarithm of the rate is a sum of trees. The counts are Poisson, or with
`family(CountFamily.NEGATIVE_BINOMIAL)` vary more, with variance $\mu + \mu^2 / \kappa$ for the mean $\mu$ and a $\kappa$ drawn with the trees. If the
counts were made over different times or populations, give these as `exposure`. Here 500 counts of visits over 1 to 5 hours have the rate
$\exp(1 + x_1)$ per hour and $\kappa = 2$; the predictions are for 1, 1 and 4 hours:

<!-- R: 3384 -->
```java
Frame visits = Frame.read(data.resolve("visits.csv"));
WrapperOptions perHour = WrapperOptions.builder().family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).exposure(visits.numbers("hours")).build();
WrapperModel visitModel = Bart.bartMachineCount(visits.without("hours", "visits").table(), visits.numbers("visits"), oneChain.apply(13), perHour, run);
Results expectedVisits = visitModel.predictCount(threeRows, new double[] {1, 1, 4}, 0.95, false, run);
double[] trueCounts = {Math.exp(1.1), Math.exp(1.5), 4 * Math.exp(1.9)};
Rounded.print(2, List.of("truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"), List.of(), trueCounts, expectedVisits.get("mean"),
        expectedVisits.get("lower"), expectedVisits.get("upper"), expectedVisits.get("pi_lower"), expectedVisits.get("pi_upper"), expectedVisits.get("prob_zero"));
```

```text
      truth      y_hat   ci_lower   ci_upper   pi_lower   pi_upper  prob_zero
          3        3.1       2.17       4.15          0         10       0.15
       4.48       4.77       3.46       6.13          0         15       0.08
      26.74      37.74      24.28      54.91          4        109          0
```

<!-- R: 3400 -->
```java
System.out.println(Rounded.vector(2, Quantiles.of(visitModel.summaryValues().get("dispersion"), new double[] {0.025, 0.5, 0.975})));
```

```text
1.85 2.18 2.55
```

`y_hat` is the expected count at the given exposure, with its credible interval; `pi_lower` and `pi_upper` are the ends of the prediction interval of
a new count, and `prob_zero` is the probability of a zero. The last line has the 0.025, 0.5 and 0.975 quantiles of the draws of $\kappa$.
*Calibration* above shows how to find out whether a Poisson model is enough. The same log-linear trees are a method for more than two classes too
(`logit`, in *More than two classes*).

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. `Bart.replicates` builds R's 9 models with the options of the model,
and `Bart.predictBartMachineArr` averages the predictions as R does:

<!-- R: 3427 -->
```java
List<BartModel> bartMachineArr = new ArrayList<>(List.of(bartMachineIt));
bartMachineArr.addAll(Bart.replicates(xIt, Response.numeric(yIt), itOptions, 9, run));
double[] yHatArr = Bart.predictBartMachineArr(bartMachineArr, xItTest, run.numThreads());
System.out.println(Report.signif(Report.errors(yItTest, yHatArr)[2], 7));
```

```text
1.187795
```

The RMSE is lower than the 1.218 of the single model, at ten times the cost.

# Saving and reproducing

This section saves a model and reads it back, also in another language, and gets the same results again.

## Model persistence across sessions and languages

A model is written to a file (`bartMachineSave`) in the engine's own format, which the packages for every language read alike: R reads it with
`bart_machine_load()`, and a model built here predicts the same in R, Python or Julia. The training data are not in the file, nor the names of the two
classes of a classification model (give them with `withClassLabels` after loading).

As in R's example, the model of the interaction data above (R's `bartMachine(X, y, seed = 1)`) is saved, loaded again and asked for the first four
rows:

<!-- R: 3465 -->
```java
Path saved = Files.createTempFile("bart_demo", ".bart");
bartMachineIt.bartMachineSave(saved);
try (BartModel loaded = (BartModel) Bart.bartMachineLoad(saved)) {
    double[] firstFour = loaded.predict(interTrain.without("y").rows(0, 4).table());
    System.out.println(Arrays.stream(firstFour).mapToObj(v -> Report.round(v, 6)).collect(Collectors.joining(" ")));
}
Files.delete(saved);
```

```text
11.793451 22.800002 17.371068 4.943553
```

The file is the engine's model file, which R's `bart_machine_save` writes too, with the same bytes for the same model. Its size in megabytes, and
whether the loaded model predicts the same:

<!-- R: 3542 -->
```java
Path demo = Files.createTempFile("bart_demo", ".bart");
bartMachineIt.bartMachineSave(demo);
System.out.println(Files.size(demo) / 1e6);
try (BartModel loadedDemo = (BartModel) Bart.bartMachineLoad(demo)) {
    DataTable firstFourRows = interTrain.without("y").rows(0, 4).table();
    System.out.println(Arrays.equals(loadedDemo.predict(firstFourRows), bartMachineIt.predict(firstFourRows)));
}
Files.delete(demo);
```

```text
1.29143
true
```

The functions that need the training data, such as `Bart.kFoldCv` and `Bart.covImportanceTest`, take it as an argument, so they work with a model that
was loaded, given the data. A loaded model predicts and gives intervals, and has its draws of $\sigma^2$ and its trees; what it does not have is the
record of its sampler (the burn-in and the acceptance of the proposals).

## Backwards compatibility

Models of R's package from before version 2.0 were Java objects, which no current version can read. They can be converted without fitting them again.
Export the model in version 1.4.5 of R's package, the last one with the Java engine. Then import the file in the current version for R, and save it as
a model file, which `bartMachineLoad` reads here:

```r
# in an R library with bartMachine 1.4.5 (needs Java)
bart_machine <- readRDS("old_model.rds")
bart_machine_export(bart_machine, "portable.rds")

# in the current bartMachine for R (no Java)
bart_machine_save(bart_machine_import("portable.rds"), "old_model.bart")
```

For a regression and a classification model with a factor and missing values, the predictions, probabilities and credible intervals after the
conversion were exactly those of version 1.4.5. The model must have been built with `serialize = TRUE`; otherwise its trees were never in the saved
file, and it has to be rebuilt. Version 1.4.5 also reads the models saved by versions 1.3.4 to 1.4.4. It needs Java 21 or later, and is on GitHub, not
on CRAN: `remotes::install_github("kapelner/bartMachine", ref = "v1.4.5", subdir = "bartMachine")`.

## Reproducibility

The `seed` makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
from the seed, so that with `numChains` a seeded model is the same for any number of threads, and on every platform:

<!-- R: 3626 -->
```java
BartModel bm4 = Bart.bartMachine(xIt, Response.numeric(yIt), itOptions, RunOptions.threads(4));
BartModel bm1 = Bart.bartMachine(xIt, Response.numeric(yIt), itOptions, RunOptions.threads(1));
System.out.println(Arrays.equals(bm4.predict(xIt), bm1.predict(xIt)));
```

```text
true
```

The seed also decides every random step of the functions that use it: the folds of `Bart.kFoldCv`, the permutations of `Bart.covImportanceTest` and
`Bart.varSelectionByPermute`, and the models of `Bart.investigateVarImportance` and `Bart.interactionInvestigator`. Calling one of them twice gives
the same result; to see how much a result varies, use another seed. Without a seed, models differ from run to run.

Without a number of chains a model has a chain per thread, so a seeded result is then reproducible for a given number of threads but differs between
numbers of threads. Results for a given seed can differ between versions, as some changed how random numbers are drawn; since version 2.2.0 a model
with a given seed is the same on every platform.

# Features for classification

The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are `Pima.te` of the R package MASS, which is under the GPL, so they are not in the
repository: they are downloaded from the Rdatasets collection the first time, and checked to be the data of R's vignette:

<!-- helper -->
```java
Path pimaFile = data.resolve("downloaded/Pima.te.csv");
String url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv";
String expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032";
if (!Files.exists(pimaFile)) {
    Files.createDirectories(pimaFile.getParent());
    HttpResponse<byte[]> got = HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).build()
            .send(HttpRequest.newBuilder(URI.create(url)).build(), HttpResponse.BodyHandlers.ofByteArray());
    if (got.statusCode() != 200) {
        throw new IOException(url + ": HTTP " + got.statusCode());
    }
    Files.write(pimaFile, got.body());
}
String sha256 = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(pimaFile)));
if (!sha256.equals(expected)) {
    throw new IllegalStateException(url + " has the SHA-256 " + sha256 + ", not " + expected + ": the numbers below are R's only for those data");
}
Frame pima = Frame.read(pimaFile).without("rownames");
```

```java
DataTable xPima = pima.without("type").table();
String[] diabetes = pima.texts("type");
System.out.println(xPima + ", " + Arrays.stream(diabetes).filter("Yes"::equals).count() + " with diabetes");
```

```text
DataTable[332 rows, columns [npreg, glu, bp, skin, bmi, ped, age]], 109 with diabetes
```

The response is a `Response.classes`: two labels, of which one is the class whose probability the model predicts. This package takes the second label
in sorted order unless it is told otherwise, so we tell it "No", which makes every probability below R's.

A model for classification has the same settings except $q$ and $\nu$, as there is no $\sigma^2$. A response of two classes makes a classification
model; it predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor. For classification,
R's `bartMachineCV` chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted probability and the
0/1 outcome), over $m \in \{50, 200\}$. Since bartMachine 2.3.0 a model for classification draws $k$ (`sampleK`); its draws are more autocorrelated,
so such a model keeps 1,500 posterior samples by default instead of 1,000, about as many effective draws as 1,000 with a fixed $k$. As $k$ is sampled,
R tries only $k = 2$, the start of every chain; the models of the folds have four chains here:

<!-- R: 3678 -->
```java
Response diabetesResponse = Response.classes(diabetes, "No");
Grid classificationGrid = Grid.builder().k(2).numTrees(50, 200).build();
CrossValidation pimaCv = Bart.kFoldCv(xPima, diabetesResponse, BartOptions.builder().numChains(4).seed(1).build(), classificationGrid, 5, run);
double[] isNo = Arrays.stream(diabetes).mapToDouble(v -> v.equals("No") ? 1 : 0).toArray();
double[] brier = new double[classificationGrid.size()];
for (int g = 0; g < brier.length; g++) {
    double[] probabilities = pimaCv.predictions().column(g);
    brier[g] = Bart.classificationErrors(isNo, probabilities, 0.5).brier();
}
int best = IntStream.range(0, brier.length).reduce((a, b) -> brier[b] < brier[a] ? b : a).orElseThrow();
BartOptions pimaOptions = classificationGrid.at(best, BartOptions.builder().seed(1).build());
BartModel bartMachinePima = Bart.bartMachine(xPima, diabetesResponse, pimaOptions, run);
System.out.printf("  bartMachine CV win: k: %s m: %d%n", Report.round(pimaOptions.k().getAsDouble(), 2), pimaOptions.numTrees());
```

```text
  bartMachine CV win: k: 2 m: 200
```

(`CrossValidation.errors()` is the error that chooses the best point: for classification the Brier score by default, as in R, or what R's
`loss_function` names. Here the Brier score and the log loss are computed from the out-of-fold probabilities.)

R's summary of a classification model gives the largest split $\hat{R}$ of $f(x)$ at 50 training rows and the confusion matrix of the training data,
with the error rates of the rows and of the columns. `Report.confusion` makes the same table of other predictions (the out-of-fold ones below):

<!-- R: 3689 -->
```java
System.out.print(bartMachinePima.summary());
```

```text
bartMachine v2.4.0 for classification

k sampled: posterior mean 2.17, 95% interval 1.47 to 3.02
training data size: n = 332 and p = 7 
built in 0.3 secs on 4 cores, 200 trees, 250 burn-in and 1500 post. samples 

split R-hat for f(x), largest of 50 training rows: 1.026 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
sampling error of the mean prediction: 0.00018 of the variance of y (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       209.000        14.000        0.063
actual Yes       38.000        71.000        0.349
use errors        0.154         0.165        0.157

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

The out-of-fold Brier score of each grid point, from the lowest:

<!-- R: 3718 -->
```java
System.out.println("  k num_trees oos_error");
IntStream.range(0, brier.length).boxed().sorted(Comparator.comparingDouble(g -> brier[g])).forEach(g -> System.out.printf("%s %d %s%n",
        Report.round(classificationGrid.at(g, BartOptions.defaults()).k().getAsDouble(), 1), classificationGrid.at(g, BartOptions.defaults()).numTrees(),
        Report.round(brier[g], 4)));
```

```text
  k num_trees oos_error
2 200 0.1577
2 50 0.158
```

With $k$ drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the
threshold does not change the model, only its labels. The threshold (R's `prob_rule_class`) is the argument `probRuleClass` of `predictClass` (and of
the summary), not a setting of the model:

<!-- R: 3758 -->
```java
BartModel bartMachinePimaDefault = Bart.bartMachine(xPima, diabetesResponse, BartOptions.builder().seed(1).build(), run);
System.out.print(bartMachinePimaDefault.summary(null, 0.7));
```

```text
bartMachine v2.4.0 for classification

k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
training data size: n = 332 and p = 7 
built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1500 post. samples 

split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       176.000        47.000        0.211
actual Yes       12.000        97.000        0.110
use errors        0.064         0.326        0.178

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:

<!-- R: 3790 -->
```java
CrossValidation pimaTenFold = Bart.kFoldCv(xPima, diabetesResponse, BartOptions.builder().numChains(4).seed(1).build(),
        Grid.builder().k(2).build(), 10, run);
double[] oosProbabilities = pimaTenFold.predictions().column(0);
Report.confusion(diabetes, oosProbabilities, 0.5, List.of("No", "Yes"));
```

```text
           predicted No predicted Yes model errors
actual No       197.000        26.000        0.117
actual Yes       49.000        60.000        0.450
use errors        0.199         0.302        0.226
```

<!-- R: 3800 -->
```java
ClassificationErrors oosErrors = Bart.classificationErrors(isNo, oosProbabilities, 0.5);
System.out.println("brier_score " + Report.signif(oosErrors.brier(), 7) + "\nlog_loss " + Report.signif(oosErrors.logLoss(), 7));
```

```text
brier_score 0.148596
log_loss 0.4595751
```

Probabilities of "No" and class labels:

<!-- R: 3821 -->
```java
DataTable firstTwo = pima.without("type").rows(0, 2).table();
System.out.println(Arrays.stream(bartMachinePima.predict(firstTwo)).mapToObj(v -> Report.round(v, 3)).collect(Collectors.joining(" ")));
```

```text
0.363 0.902
```

<!-- R: 3827 -->
```java
System.out.println(String.join(" ", bartMachinePima.predictClass(firstTwo, 0.5)));
```

```text
Yes No
```

In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-$R^2$, and the $p$ value is the
share of samples, again counting the model itself, with a *lower or equal* error. For `age`:

<!-- R: 3850 -->
```java
PermutationTest ageTest = Bart.covImportanceTest(xPima, diabetesResponse, pimaOptions, List.of("age"), 100, run);
System.out.println("p = " + Report.signif(ageTest.pValue(), 7));
Plots.covImportanceTest(ageTest, true, xPima.rows(), "bartMachine test for importance of age").savePng(figures.resolve("cov_test_age.png"), 600, 450);
```

```text
p = 0.07920792
```

![Test of age](vignette-figures/cov_test_age.png)

Its effect, controlling for the other predictors, is not significant at the 5% level ($p = 8/101 \approx 0.079$): 7 of the 100 null samples, built
without the information in `age`, classify at least as well as the model. Partial dependence is on the probit scale of the probability of "No", which
falls with glucose roughly linearly:

```java
double[] gluAt = Quantiles.of(pima.numbers("glu"), levels);
bartMachinePima.pdPlot(xPima, "glu", gluAt).figure().savePng(figures.resolve("pd_glu.png"), 600, 450);
```

![Partial dependence on glucose](vignette-figures/pd_glu.png)

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

<!-- R: 3898 -->
```java
Intervals pimaIntervals = bartMachinePima.calcCredibleIntervals(firstTwo, 0.95);
System.out.println("ci_lower ci_upper");
for (int i = 0; i < 2; i++) {
    System.out.println(Report.round(pimaIntervals.lower()[i], 3) + " " + Report.round(pimaIntervals.upper()[i], 3));
}
```

```text
ci_lower ci_upper
0.106 0.697
0.698 0.99
```

`bartMachineGetPosterior()` returns the draws of the probabilities.

Whether the probabilities mean what they say is checked by `checkCalibration` (see *Calibration* above). For classification it compares the predicted
probability of the target level with its observed share:

<!-- R: 3917 -->
```java
ModelCheck pimaCalibration = bartMachinePima.checkCalibration(xPima, checking, run);
System.out.print(pimaCalibration);
pimaCalibration.figure().savePng(figures.resolve("calibration_pima.png"), 600, 450);
```

```text
  level     test statistic df   p_value   n
1    No location 0.1536027 NA 0.8779230 332
2    No   spread 0.8364503 NA 0.4029016 332
```

`location` compares the number of subjects with "No" with the sum of their probabilities, and `spread` is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.

![Calibration of the classification model](vignette-figures/calibration_pima.png)

The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.

**More about these models.** The log loss or the misclassification rate can choose the hyperparameters instead of the Brier score (`lossFunction`).
The misclassification rate ignores how good the predicted probabilities are and, rounded to three decimals, often ties across the grid. With a fixed
$k$ the grid for $k$ is $\{0.5, 1, 2\}$: a smaller $k$ shrinks the probabilities less toward the middle, and in our benchmarks this grid lowered the
Brier score on held-out data by up to 16%. Before the threshold was raised, 34.9% of the true "Yes" were predicted as "No"; with 0.7 it is 11.0%.

## More than two classes

A response with $K > 2$ classes gives a multiclass model, chosen by `multiclassMethod`. `sequential` fits $K-1$ probit models: in the order of
`classOrder` (by default that of the classes), model $k$ is fit to the records of classes $k, \ldots, K$ and gives
$q_k(\mathbf{x}) = P(Y = k \mid Y \ge k, \mathbf{x})$, so that $P(Y = k \mid \mathbf{x}) = q_k(\mathbf{x}) \prod_{j<k} (1 - q_j(\mathbf{x}))$. The
models have independent posteriors, so every combination of their draws is a posterior draw of the class probabilities. `probit_independent` (the
default) is the multinomial probit of Kindo, Wang and Peña (2016) with independent latent utilities $W_k \sim N(G_k(\mathbf{x}), 1)$, one sum of trees
per class and no reference class, and `probit` the multinomial probit with $K-1$ correlated utilities relative to `referenceClass` and their
covariance matrix (whose first diagonal element is 1), drawn from its full conditional in the parameterisation of McCulloch, Polson and Rossi (2000),
which keeps every step an exact Gibbs step. In every method each forest is updated by an ordinary BART step, so the Gibbs sampler draws from the exact
posterior. Predictions are a probability per row and class, the posterior draws also have one per draw, and credible intervals two ends per row and
class.

The example is the `iris` data (Fisher 1936), split by R into 100 training and 50 test rows. The probabilities of the classes setosa, versicolor and
virginica at three test rows:

<!-- R: 3966 -->
```java
Frame irisTrain = Frame.read(data.resolve("iris_train.csv")), irisTest = Frame.read(data.resolve("iris_test.csv"));
DataTable xIris = irisTrain.without("Species").table(), xIrisTest = irisTest.without("Species").table();
Response species = Response.classes(irisTrain.texts("Species"));
MulticlassOptions sequential = MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.SEQUENTIAL).build();
MulticlassModel mcSequential = Bart.bartMachineMulticlass(xIris, species, oneChain.apply(1), sequential, run);
Matrix ofThree = mcSequential.predict(irisTest.rows(0, 19, 39).without("Species").table(), run);
Rounded.print(3, mcSequential.classLabels(), List.of(), ofThree.column(0), ofThree.column(1), ofThree.column(2));
```

```text
     setosa versicolor  virginica
      0.965      0.033      0.002
      0.026      0.907      0.066
      0.007      0.113       0.88
```

and the share of misclassified test rows, the multiclass Brier score and the log loss:

<!-- R: 3980 -->
```java
Consumer<MulticlassModel> printTestErrors = model -> {
    Results e = model.bartPredictForTestData(xIrisTest, irisTest.texts("Species"), run).errors();
    Rounded.print(3, List.of("error", "brier", "log_loss"), List.of(), e.get("misclassified"), e.get("brier"), e.get("log_loss"));
};
printTestErrors.accept(mcSequential);
```

```text
      error      brier   log_loss
       0.04      0.065      0.158
```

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

<!-- R: 4015 -->
```java
MulticlassOptions logLinear = MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.LOGIT).build();
printTestErrors.accept(Bart.bartMachineMulticlass(xIris, species, oneChain.apply(1), logLinear, run));
```

```text
      error      brier   log_loss
       0.04      0.059      0.135
```

In the calibration study it had a lower log loss than the default on five of the seven real data sets, but was slightly worse in six of seven
simulations, took longer, and with 26 classes its 95% credible intervals held the true probability only 90% of the time. So consider it when good
class probabilities matter most, and compare it with the default on your own data.

The functions that tune, test and explain a model work for multiclass models too, all computed in the engine. The cross-validation of hyperparameters
tries a grid of numbers of trees, $k$ and $\alpha$ by the out-of-fold class probabilities (by default their multiclass Brier score); the covariate
test compares the in-sample multiclass Brier score of the model with those of models fit with the covariates permuted (one test for all classes); the
partial dependence is that of every class probability, one panel per class; and the convergence diagnostics report $\hat{R}$ and the effective sample
size of the number of leaves of every forest and of every class probability at the rows they check.

The grid, with $k$, the number of trees, the Brier score and the log loss, the best setting first:

<!-- R: 4046 -->
```java
CvOptions irisGrid = CvOptions.builder().numTreesCvs(20, 50).kCvs(1, 2).kFolds(3).build();
Results irisStats = Bart.bartMachineMulticlassCV(xIris, species, oneChain.apply(1), MulticlassOptions.defaults(), irisGrid, run).cvStats();
Rounded.print(3, List.of("k", "num_trees", "brier", "log_loss"), List.of(), irisStats.get("k"), irisStats.get("num_trees"), irisStats.get("brier_score"),
        irisStats.get("log_loss"));
```

```text
          k  num_trees      brier   log_loss
          1         20      0.091      0.173
          1         50      0.093      0.178
          2         20      0.103      0.221
          2         50      0.115      0.242
```

The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:

<!-- R: 4059 -->
```java
MulticlassModel mcDefault = Bart.bartMachineMulticlass(xIris, species, oneChain.apply(1), MulticlassOptions.defaults(), run);
double[] petalLengths = Quantiles.of(irisTrain.numbers("Petal.Length"), new double[] {0.1, 0.5, 0.9});
Map<String, Matrix> averageByClass = mcDefault.pdPlot(xIris, "Petal.Length", petalLengths, 0.95, false, run.numThreads()).averages();   // by class: values x draws
Rounded.print(3, mcDefault.classLabels(), List.of(), mcDefault.classLabels().stream().map(c -> averageByClass.get(c).rowMeans()).toArray(double[][]::new));
```

```text
     setosa versicolor  virginica
      0.501      0.355      0.143
      0.259      0.495      0.245
      0.168      0.168      0.664
```

And the $p$-value of the test of the petal width:

<!-- R: 4072 -->
```java
PermutationTest width = MulticlassModel.covImportanceTest(xIris, species, oneChain.apply(1), MulticlassOptions.defaults(), List.of("Petal.Width"), 20, run);
System.out.println(Report.round(width.pValue(), 8));
```

```text
0.04761905
```

All 20 models with the petal width permuted fit the training data worse than the model (the smallest possible p-value with 20 permutations, 1/21).

## Ordinal responses

An ordered response with three or more levels gives a cumulative probit model: level $k$ is observed when
$c_{k-1} < f(\mathbf{x}) + \varepsilon \le c_k$, $\varepsilon \sim N(0, 1)$, with $c_1 = 0$ (the trees carry the location). The latent variables are
drawn between their cutpoints, and the cutpoints by a random-walk Metropolis step on the logarithms of their gaps with the latent variables integrated
out (Cowles 1996). The probit link is the default. `ordinalLink(OrdinalLink.CLOGLOG)` gives instead the cumulative complementary log-log model,
$P(y \le k) = 1 - \exp(-\exp(c_k - f(\mathbf{x})))$, as in Alam and Linero (2025): the sampler draws for each row a latent exponential time with rate
$\lambda(\mathbf{x}) = e^{-f(\mathbf{x})}$ between $e^{c_{k-1}}$ and $e^{c_k}$, and the trees' leaves are the logarithms of gamma-distributed factors
of $\lambda$, so every step is a conjugate Gibbs or Metropolis step. The link matters mostly for the intervals: on data simulated with one link, the
95% intervals of the class probabilities of the model with the other link cover too little, most of all in the outermost levels, and the more so the
more data there are, while they are conservative with the right link. The log loss barely differs, so it is a poor guide to the link; the error of the
probabilities differs more, and increasingly with $n$.

`Bart.bartMachineOrdinal` fits these models. Here a grade from poor to excellent rises with `x1` (500 rows drawn by R with `set.seed(3)`). The
probabilities of the four levels at a low and a high `x1`:

<!-- R: 4111 -->
```java
Frame grades = Frame.read(data.resolve("ordinal.csv"));
List<String> gradeLevels = List.of("poor", "fair", "good", "excellent");
ExtendedModel ordinal = Bart.bartMachineOrdinal(grades.without("y").table(), grades.texts("y"), gradeLevels, oneChain.apply(3), ExtendedOptions.defaults(), run);
DataTable lowAndHigh = DataTable.builder().numbers("x1", new double[] {0.1, 0.9}).numbers("x2", new double[] {0.5, 0.5}).build();
Matrix levelProbs = ordinal.predict(lowAndHigh, 0.95, false, run).matrix("class_probs");
Rounded.print(3, gradeLevels, List.of(), levelProbs.column(0), levelProbs.column(1), levelProbs.column(2), levelProbs.column(3));
```

```text
       poor       fair       good  excellent
       0.44      0.364      0.166       0.03
       0.01      0.082       0.29      0.618
```

The posterior means of the cutpoints, which `getCutpoints` gives:

<!-- R: 4126 -->
```java
System.out.println(Rounded.vector(2, ordinal.getCutpoints().columnMeans()));
```

```text
0 1.05 2.12
```


# Models built on the fits

bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. Each takes the covariates as a `DataTable`, its responses, the `BartOptions` of every forest it builds and
`WrapperOptions` of its own (`WrapperOptions.defaults()` for the defaults), and gives a `WrapperModel`, whose results are `Results`: arrays of numbers
by R's names, with their dimensions. Their files are version 3 of the model file, which R reads too.

In Java they are built by `Bart.bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`, `bartMachineRecurrent` and
`bartMachineHurdle`. Each derives data from the user's, fits one or more ordinary BART models to them and summarizes their posterior draws, all in the
C++ engine. As above, `numChains(4)` makes the numbers R's, whose vignette runs on four cores.

## Causal effects

The effects are estimated as Hill (2011) proposed: the response surface $f(\mathbf{x}, z)$ is a BART model with the treatment as one more covariate,
every unit is predicted under treatment and under control, and the differences $f(\mathbf{x}_i, 1) - f(\mathbf{x}_i, 0)$ of the posterior draws are
draws of the individual effects. Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect
on the treated (ATT) and on the controls (ATC); they are averages over the units in the data, the conditional average effects of R's bartCause. The
estimated propensity score as a covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho
2020). A binary response is fit by classification (`WrapperOptions.Builder.binary(true)`), and the effects are then differences of probabilities.

A binary treatment $z$ whose effect grows with $x_2$, and a confounder $x_1$ that drives both the treatment and the response (500 rows drawn by R with
`set.seed(1)`, in `data/causal.csv`). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
propensity score is far from those of the other group are flagged (the rule "sd"):

<!-- R: 4171 -->
```java
Frame causalData = Frame.read(data.resolve("causal.csv"));
BartOptions wrapperFits = BartOptions.builder().numChains(4).seed(1).build();
WrapperModel causal = Bart.bartMachineCausal(causalData.without("z", "y").table(), causalData.numbers("z"), causalData.numbers("y"),
        wrapperFits, WrapperOptions.defaults(), run);
Results causalSummary = causal.summaryValues();
Matrix estimates = causalSummary.matrix("estimates"); // ATE, ATT, ATC by mean, sd, lower, upper
int units = (int) causalSummary.scalar("num_units"), treated = (int) causalSummary.scalar("num_treated");
int[] unitCounts = {units, treated, units - treated};
System.out.println("causal effects of a binary treatment (continuous response)");
System.out.printf("n = %d (%d treated), propensity score as covariate: estimated%n", units, treated);
System.out.printf("overlap rule \"sd\" flags %d units%n%n", (int) causalSummary.scalar("num_flagged"));
System.out.println(" estimand estimate      sd lower_95 upper_95   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%9s %8s %7s %8s %8s %3d%n", List.of("ATE", "ATT", "ATC").get(i), Report.round(estimates.get(i, 0), 3),
            Report.round(estimates.get(i, 1), 5), Report.round(estimates.get(i, 2), 3), Report.round(estimates.get(i, 3), 3), unitCounts[i]);
}
```

```text
causal effects of a binary treatment (continuous response)
n = 500 (263 treated), propensity score as covariate: estimated
overlap rule "sd" flags 14 units

 estimand estimate      sd lower_95 upper_95   n
      ATE    1.278 0.09898    1.091     1.48 500
      ATT    1.299 0.10657     1.08    1.517 263
      ATC    1.253 0.10702    1.048    1.464 237
```

The effect of the treatment is $1 + x_2$, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits; here the
same table:

<!-- R: 4204 -->
```java
System.out.println("term  estimate  std.error  conf.low conf.high   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%-4s %9s %10s %9s %9s %3d%n", List.of("ATE", "ATT", "ATC").get(i), Report.signif(estimates.get(i, 0), 7),
            Report.round(estimates.get(i, 1), 8), Report.signif(estimates.get(i, 2), 7), Report.signif(estimates.get(i, 3), 7), unitCounts[i]);
}
```

```text
term  estimate  std.error  conf.low conf.high   n
ATE   1.277571 0.09897919  1.090626  1.479518 500
ATT   1.299431  0.1065732  1.080369   1.51691 263
ATC   1.253312 0.10701538  1.048388   1.46429 237
```

`predictCausal` gives the individual effects at new rows, and `fitResults()` those at the training rows (`cate_mean`, `cate_lower`, ...).
`fitResults()` also holds `cate_sd` and the draws (`cate_draws`).

Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause (`WrapperOptions.Builder.overlapRule`: `SD` or `CHISQ`),
and are left out of the averages with `excludeFlagged(true)`.

The sparse prior (see *Informed prior information on covariates*), the default of the other models, is off here (`sparse(false)`), in the model of the
response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the prior
can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at their
stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is large, so
set `sparse(true)` if you expect one of the two. When treatment was more likely for units with a higher expected response, the default overestimated
absent and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.

| Average effect | Sparse prior | Bias | RMSE | Coverage | Found |
|---|---|---|---|---|---|
| 0 | off (default) | 0.025 (0.005) | 0.176 | 96.4% | 3.6% |
| | on | 0.016 (0.003) | 0.112 | 99.2% | 0.8% |
| 0.5 | off (default) | -0.010 (0.005) | 0.185 | 95.1% | 72.7% |
| | on | -0.060 (0.006) | 0.211 | 92.4% | 51.6% |
| 1.5 | off (default) | -0.019 (0.006) | 0.190 | 95.3% | 100.0% |
| | on | -0.014 (0.005) | 0.177 | 95.9% | 99.8% |

Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates (`calibration/causal/small_effects/` in the
repository).

Since version 2.4.0 there is a middle way for observational studies with many covariates of which few matter: with `sparseCovariatesOnly` the sparse
prior is used for the covariates, while the treatment and the propensity score keep a fixed share of the splits. In simulations with a numeric
response this lowered the RMSE of the average effect by 5 to 7% with 5 and 20 covariates and by about 20% with 100, at a similar coverage. It gained
little in randomized trials with few covariates, next to nothing for binary responses, and nothing where half of the covariates matter, so it is off
by default.

**Checking the assumptions.** An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
covariates that the adjustment balances, and no unmeasured confounder. `checkCausalAssumptions` looks at the first two, and says for the third, which
no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average effect
(ATE), and the observed covariates as benchmarks:

<!-- R: 4250 -->
```java
ModelCheck assumptions = causal.checkCausalAssumptions(causalData.without("z", "y").table(), checking, run);
CheckTable balance = assumptions.balance();
List<String> difference = Tests.column(Arrays.stream(balance.numbers("difference")));
List<String> weightedDifference = Tests.column(Arrays.stream(balance.numbers("weighted_difference")));
System.out.printf("%9s %12s %19s%n", "covariate", "difference", "weighted_difference");
for (int i = 0; i < balance.rows(); i++) {
    System.out.printf("%9s %12s %19s%n", balance.texts("covariate").get(i), difference.get(i), weightedDifference.get(i));
}
```

```text
covariate   difference weighted_difference
       x1  0.635299786         0.067878309
       x2  0.007213029        -0.002564045
```

<!-- R: 4259 -->
```java
CheckTable sensitivity = assumptions.sensitivity(); // its first row is the ATE
for (String column : List.of("estimate", "lower", "strength_estimate", "strength_interval")) {
    System.out.printf("%17s %s%n", column, Report.signif(sensitivity.numbers(column)[0], 7));
}
```

```text
         estimate 1.277571
            lower 1.090626
strength_estimate 0.8171452
strength_interval 0.754996
```

<!-- R: 4267 -->
```java
CheckTable benchmarks = assumptions.benchmarks();
List<List<String>> strengths = Stream.of("difference", "effect", "bias").map(c -> Tests.column(Arrays.stream(benchmarks.numbers(c)))).toList();
System.out.printf("%9s %11s %9s %11s%n", "covariate", "difference", "effect", "bias");
for (int i = 0; i < benchmarks.rows(); i++) {
    System.out.printf("%9s %11s %9s %11s%n", benchmarks.texts("covariate").get(i), strengths.get(0).get(i), strengths.get(1).get(i), strengths.get(2).get(i));
}
assumptions.figures().get("sensitivity").savePng(figures.resolve("causal_sensitivity.png"), 600, 450);
```

```text
covariate  difference    effect        bias
       x1  0.60590574 0.5267472  0.61065203
       x2 -0.03204808 0.4425192 -0.02713443
```

The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
it is. Before weighting, the means of $x_1$ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves
0.07, below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much
its response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations *and*
change the response by 0.75 standard deviations for each of its own. The observed $x_1$ has 0.61 and 0.53, so a confounder stronger than the strongest
observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.

![Sensitivity of the average effect to an unmeasured confounder](vignette-figures/causal_sensitivity.png)

In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
points are the observed covariates.

## Bayesian causal forests

`Bart.bartMachineBcf` fits the Bayesian causal forest of Hahn, Murray and Carvalho (2020),
$Y = \mu(\mathbf{x}, \hat\pi) + b(\mathbf{x})Z + \varepsilon$ for a binary treatment $Z$, in one Gibbs sampler with two forests. The forest of the
effect $b(\mathbf{x})$ has 50 shallow trees ($\alpha = 0.25$, $\beta = 3$), and its leaf updates weight each row by $Z^2$, so only treated rows inform
it. The propensity score $\hat\pi$, estimated by a probit bartMachine unless it is given, is a predictor of $\mu$. In R the function for causal
effects offers it too, as `method = "bcf"`; here it is this function that gives the same results.

On the data of *Causal effects*, $f(\mathbf{x}, 0) = \mu(\mathbf{x})$ and $f(\mathbf{x}, 1) = \mu(\mathbf{x}) + b(\mathbf{x})$, whose second forest
shrinks the effect toward homogeneity. The averages and the overlap flags are as there:

<!-- R: 4303 -->
```java
Frame causalAgain = Frame.read(data.resolve("causal.csv"));
BcfModel bcf = Bart.bartMachineBcf(causalAgain.without("z", "y").table(), causalAgain.numbers("z"), causalAgain.numbers("y"),
        BcfModel.defaultOptions().toBuilder().numChains(4).seed(1).build(), BcfOptions.defaults(), run);
Matrix bcfEstimates = bcf.summaryValues().matrix("estimates");
double[] averaged = bcf.summaryValues().get("num_averaged");
System.out.printf("n = %d (%d treated), overlap rule \"sd\" flags %d units%n%n", (int) averaged[0], (int) averaged[1], (int) bcf.summaryValues().scalar("num_flagged"));
System.out.println(" estimand estimate      sd lower_95 upper_95   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%9s %8s %7s %8s %8s %3d%n", List.of("ATE", "ATT", "ATC").get(i), Report.round(bcfEstimates.get(i, 0), 3),
            Report.round(bcfEstimates.get(i, 1), 5), Report.round(bcfEstimates.get(i, 2), 3), Report.round(bcfEstimates.get(i, 3), 3), (int) averaged[i]);
}
```

```text
n = 500 (263 treated), overlap rule "sd" flags 33 units

 estimand estimate      sd lower_95 upper_95   n
      ATE    1.283 0.09757    1.094    1.473 500
      ATT    1.302 0.10416    1.094    1.506 263
      ATC    1.261 0.11016    1.054     1.48 237
```

The second example has the true propensity scores (500 rows drawn by R with `set.seed(5)`). The 0.025, 0.5 and 0.975 quantiles of the draws of the
average effect:

<!-- R: 4335 -->
```java
Frame bcfData = Frame.read(data.resolve("bcf.csv"));
BcfModel forest = Bart.bartMachineBcf(bcfData.without("propensity", "z", "y").table(), bcfData.numbers("z"), bcfData.numbers("y"),
        BcfModel.defaultOptions().toBuilder().numChains(1).seed(5).build(), BcfOptions.builder().propensityScores(bcfData.numbers("propensity")).build(), run);
System.out.println(Rounded.vector(2, Quantiles.of(forest.summaryValues().get("ate_draws"), new double[] {0.025, 0.5, 0.975})));
```

```text
1.87 1.96 2.05
```

`bcfEffects` gives the effects at new rows:

<!-- R: 4350 -->
```java
DataTable bcfRows = DataTable.builder().numbers("x1", new double[] {0.5, 0.5}).numbers("x2", new double[] {0.1, 0.9}).build();
System.out.println(Rounded.vector(2, forest.bcfEffects(bcfRows, new double[] {0.5, 0.5}, 0.95, run).get("cate_mean")));
```

```text
1 2.75
```

The true average effect over the rows is about 2, and the true effects at the two new rows are 1.2 and 2.8.

## Survival times

Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them, form a grid
$t_1 < \dots < t_K$. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then and 0
otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard
$h(t_j \mid \mathbf{x}) = \Phi(f(t_j, \mathbf{x}))$ without assuming proportional hazards, and every posterior draw of $f$ gives one of the survival
function $S(t_j \mid \mathbf{x}) = \prod_{l \leq j} (1 - h(t_l \mid \mathbf{x}))$.

The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like
`Pima.te`; as in R, the rows with a missing value in the five columns used are left out, and the event is `status == 2`. The model is a discrete-time
probit model on a grid of 20 times, with the time as a covariate:

<!-- helper -->
```java
Path lungFile = data.resolve("downloaded/lung.csv");
String lungUrl = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv";
String lungExpected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6";
if (!Files.exists(lungFile)) {
    Files.createDirectories(lungFile.getParent());
    HttpResponse<byte[]> got = HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).build()
            .send(HttpRequest.newBuilder(URI.create(lungUrl)).build(), HttpResponse.BodyHandlers.ofByteArray());
    if (got.statusCode() != 200) {
        throw new IOException(lungUrl + ": HTTP " + got.statusCode());
    }
    Files.write(lungFile, got.body());
}
String lungSha256 = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(lungFile)));
if (!lungSha256.equals(lungExpected)) {
    throw new IllegalStateException(lungUrl + " has the SHA-256 " + lungSha256 + ", not " + lungExpected + ": the numbers below are R's only for those data");
}
Frame lung = Frame.read(lungFile).without("rownames");
lung = new Frame(List.of("time", "status", "age", "sex", "ph.ecog"), Stream.of("time", "status", "age", "sex", "ph.ecog")
        .map(lung::texts).toList()).completeRows();                                     // R's na.omit() of these columns
```

<!-- R: 4376 -->
```java
DataTable lungX = lung.without("time", "status").table();
int[] died = Arrays.stream(lung.numbers("status")).mapToInt(s -> s == 2 ? 1 : 0).toArray();
WrapperModel surv = Bart.bartMachineSurvival(lungX, lung.numbers("time"), died, wrapperFits.toBuilder().numChains(0).build(),
        WrapperOptions.builder().numTimePoints(20).build(), run);
DataTable newPatients = DataTable.builder().numbers("age", new double[] {62, 62}).numbers("sex", new double[] {1, 2})
        .numbers("ph.ecog", new double[] {1, 1}).build();
Results curves = surv.predictSurvival(newPatients, 365, 0.95, run.numThreads());
double[] grid = curves.get("times");
Matrix survival = curves.matrix("survival_mean"); // times x rows
System.out.println("     " + IntStream.range(0, 6).mapToObj(j -> String.format("%6s", Report.round(grid[j], 0))).collect(Collectors.joining()));
for (int i = 0; i < 2; i++) {
    int row = i;
    System.out.println("[" + (i + 1) + ",] " + IntStream.range(0, 6).mapToObj(j -> String.format("%6s", Report.round(survival.get(j, row), 3)))
            .collect(Collectors.joining()));
}
```

```text
         53    81   107   145   167   181
[1,]  0.937  0.88 0.824 0.771 0.722 0.677
[2,]  0.969 0.938 0.907 0.877 0.849 0.822
```

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:

<!-- R: 4391 -->
```java
System.out.println("estimate lower upper");
for (int i = 0; i < 2; i++) {
    System.out.printf("%8s %5s %5s%n", Report.round(curves.get("median_estimate")[i], 0), Report.round(curves.get("median_lower")[i], 0),
            Report.round(curves.get("median_upper")[i], 0));
}
```

```text
estimate lower upper
     284   210   363
     457   301   624
```

The restricted mean survival time up to 365 days, the expected days alive in the first year:

<!-- R: 4399 -->
```java
System.out.println("estimate   sd lower upper");
for (int i = 0; i < 2; i++) {
    System.out.printf("%8s %4s %5s %5s%n", Report.round(curves.get("rmst_mean")[i], 1), Report.round(curves.get("rmst_sd")[i], 1),
            Report.round(curves.get("rmst_lower")[i], 1), Report.round(curves.get("rmst_upper")[i], 1));
}
```

```text
estimate   sd lower upper
     256 15.2 224.5 286.2
   300.7 15.4 267.9 327.9
```

The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid
and over the whole grid (the last row):

<!-- R: 4418 -->
```java
Frame women = lung.withMissing("sex"), men = lung.withMissing("sex");
Arrays.fill(women.texts("sex"), "2");
Arrays.fill(men.texts("sex"), "1");
Results hr = surv.bartMachineHazardRatio(women.without("time", "status").table(), men.without("time", "status").table(), 1, 0.95, run.numThreads());
int last = hr.get("mean").length - 1;
System.out.println("   time estimate   median     lower     upper");
System.out.printf("average %s %s %s %s%n", Report.signif(hr.get("mean")[last], 7), Report.signif(hr.get("median")[last], 7),
        Report.signif(hr.get("lower")[last], 7), Report.signif(hr.get("upper")[last], 7));
```

```text
   time estimate   median     lower     upper
average 0.6695904 0.6610069 0.5015585 0.8777568
```

Women die at about two thirds of the rate of men.

**Checking the predictions.** `checkSurvivalPredictions` predicts every patient out of fold and compares with what happened:

<!-- R: 4431 -->
```java
System.out.print(surv.checkSurvivalPredictions(lungX, checking, run));
```

```text
Survival predictions of 227 subjects (164 events), out of fold (5 folds)

summary:
             measure estimate lower upper
         concordance   0.6171 0.566 0.669
    integrated_brier   0.1752    NA    NA
 integrated_brier_km   0.1841    NA    NA
        scaled_brier   0.0483    NA    NA

risk groups:
            group   n observed expected statistic p_value
 1 (highest risk)  75       59     73.2   -1.7894  0.0735
                2  76       61     49.2    1.7804  0.0750
  3 (lowest risk)  76       44     41.9    0.3459  0.7294
              all 227      164    164.2   -0.0188  0.9850
```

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
independent and their draws can be paired. `predictSurvival` adds the cumulative incidence of each type of event.

With causes 1, ..., C of the event (and 0 for censoring), a forest per cause $c$ gives the probability of an event of cause $c$ at each time for the
subjects at risk who had none of the events of causes $1, \ldots, c - 1$ there (as R's `bart_machine_competing_risks`); the cumulative incidence of
each cause follows. 400 subjects with two causes whose hazards grow with $x_1$ and $x_2$ (drawn by R with `set.seed(2)`):

<!-- R: 4470 -->
```java
Frame risksData = Frame.read(data.resolve("competing_risks.csv"));
WrapperModel risks = Bart.bartMachineCompetingRisks(risksData.without("time", "cause").table(), risksData.numbers("time"),
        Arrays.stream(risksData.numbers("cause")).mapToInt(c -> (int) c).toArray(), wrapperFits, WrapperOptions.builder().numTimePoints(15).build(), run);
DataTable twoRows = DataTable.builder().numbers("x1", new double[] {0.9, 0.1}).numbers("x2", new double[] {0.1, 0.9}).build();
Results riskCurves = risks.predictSurvival(twoRows, Double.NaN, 0.95, run.numThreads());
double[] riskTimes = riskCurves.get("times");
Matrix incidence = riskCurves.matrix("incidence_mean"); // times x (rows, then events)
int[] at = {4, 9, 14};
for (int c = 0; c < 2; c++) {
    System.out.printf(", , event_%d%n%n", c + 1);
    System.out.println("     " + Arrays.stream(at).mapToObj(j -> String.format(" %10.7f", riskTimes[j])).collect(Collectors.joining()));
    for (int i = 0; i < 2; i++) {
        int column = i + 2 * c;
        System.out.println("[" + (i + 1) + ",] " + Arrays.stream(at).mapToObj(j -> String.format(" %10s", Report.round(incidence.get(j, column), 3)))
                .collect(Collectors.joining()));
    }
    System.out.println();
}
```

```text
, , event_1

       0.6254740  1.6173690 12.7674382
[1,]       0.332      0.633      0.814
[2,]        0.12      0.223      0.291

, , event_2

       0.6254740  1.6173690 12.7674382
[1,]       0.062      0.112      0.169
[2,]       0.267      0.531        0.7

```

### Recurrent events

Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. Its running sum over the records of a subject is the expected number of events up to that time given the history.

200 subjects followed for 20 to 60 days, with events whose daily probability grows with $x$ (drawn by R with `set.seed(3)`; the days of the events are
in `data/recurrent_events.csv`). The model is a probit model of the intensity on the person-days, with the time, the number of earlier events and the
time since the last as covariates; the expected numbers of events per subject follow:

<!-- R: 4507 -->
```java
Frame subjects = Frame.read(data.resolve("recurrent.csv")), events = Frame.read(data.resolve("recurrent_events.csv"));
double[] endTime = subjects.numbers("end_time");
List<List<Double>> history = new ArrayList<>();
for (int i = 0; i < subjects.rows(); i++) {
    history.add(new ArrayList<>());
}
double[] eventSubject = events.numbers("subject"), eventTime = events.numbers("time");
for (int k = 0; k < eventSubject.length; k++) {
    history.get((int) eventSubject[k] - 1).add(eventTime[k]);
}
double[][] eventTimes = history.stream().map(h -> h.stream().mapToDouble(Double::doubleValue).toArray()).toArray(double[][]::new);
DataTable subjectX = subjects.without("end_time").table();
WrapperModel recurrent = Bart.bartMachineRecurrent(subjectX, eventTimes, endTime, wrapperFits, WrapperOptions.defaults(), run);
Results expectedEvents = recurrent.predictRecurrent(subjectX, eventTimes, endTime, 0.95, run.numThreads());
double[] xs = subjects.numbers("x");
System.out.println("      x end_time observed estimate    sd lower upper");
for (int i = 0; i < 3; i++) {
    System.out.printf("%d %5s %8d %8d %8s %5s %5s %5s%n", i + 1, Report.round(xs[i], 3), (int) endTime[i], eventTimes[i].length,
            Report.round(expectedEvents.get("expected_mean")[i], 3), Report.round(expectedEvents.get("expected_sd")[i], 3),
            Report.round(expectedEvents.get("expected_lower")[i], 3), Report.round(expectedEvents.get("expected_upper")[i], 3));
}
```

```text
      x end_time observed estimate    sd lower upper
1 0.168       23        1     0.83 0.167 0.499 1.147
2 0.808       29        2    3.667 0.376 2.955 4.438
3 0.385       42        1    2.149 0.394 1.281 2.876
```

## Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model fits two forests, as in the two-part models of Linero et al. (2020): probit BART of whether
$y > 0$, with probability $p(\mathbf{x})$, and BART regression of $\log y$ (the log scale is the default) on the rows with $y > 0$, with mean
$\mu(\mathbf{x})$ and error variance $\sigma^2$. Each pair of posterior draws gives a draw of the mean response
$p(\mathbf{x}) \exp(\mu(\mathbf{x}) + \sigma^2 / 2)$ and one from the posterior predictive distribution, which is zero with probability
$1 - p(\mathbf{x})$ and log-normal otherwise.

500 rows whose response is 0 with a probability that falls with $x_1$ (drawn by R with `set.seed(4)`):

<!-- R: 4541 -->
```java
Frame hurdleData = Frame.read(data.resolve("hurdle.csv"));
WrapperModel hurdle = Bart.bartMachineHurdle(hurdleData.without("y").table(), hurdleData.numbers("y"), wrapperFits, WrapperOptions.defaults(), run);
DataTable hurdleNew = DataTable.builder().numbers("x1", new double[] {0.1, 0.9}).numbers("x2", new double[] {0.5, 0.5}).build();
Results h = hurdle.predictHurdle(hurdleNew, 0.95, null, false, run.numThreads());
String[] hurdleColumns = {"mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"};
System.out.println("  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean");
for (int i = 0; i < 2; i++) {
    int row = i;
    System.out.println((i + 1) + " " + Arrays.stream(hurdleColumns).map(c -> String.format("%8s", Report.round(h.get(c)[row], 3)))
            .collect(Collectors.joining(" ")));
}
```

```text
  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean
1    1.379    0.589    2.453        0    9.013    0.745    5.417
2    3.309    2.354     4.55        0    9.544    0.192    4.102
```

`y_hat` is the posterior mean of $E(y \mid \mathbf{x})$ with its credible interval; the prediction interval of a new response starts at zero for both
rows. The probability of a zero falls from 0.745 to 0.192 between the two rows.

The prediction interval of a new response starts at zero for both rows, which have a zero with probability 0.745 and 0.192.

## Prior weights, constraints and missing values

The settings `covPriorVec`, `interactionConstraints`, `useMissingData` and `missingIndicators` of `BartOptions` work in all five models. The models
add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector with a weight
per column of the covariates gives the added columns weight 1; `WrapperOptions.Builder.addedWeights` sets theirs too. An added column that no group of
`interactionConstraints` names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the covariates
and the hazard with time. A group may also name an added column, which then belongs to the groups that name it only. Missing values in the covariates
are handled by the trees as in plain models (Kapelner and Bleich 2015), in the propensity model and the person-time records too.

The options of the forests apply to every forest of a model: missing values in the covariates, prior weights and interaction constraints, which may
name the columns that the model adds (here `propensity_score` and `treatment`, numbered after the covariates). 500 rows with a constant effect of 1.5,
of which a quarter miss $x_2$ (drawn by R with `set.seed(5)`); with the treatment in a group of its own, the effect cannot depend on the covariates:

<!-- R: 4584 -->
```java
Frame optionsData = Frame.read(data.resolve("wrapper_options.csv"));
WrapperModel constrained = Bart.bartMachineCausal(optionsData.without("z", "y").table(), optionsData.numbers("z"), optionsData.numbers("y"),
        wrapperFits.toBuilder().useMissingData(true)
                .interactionConstraints(List.of(List.of("x1", "x2", "propensity_score"), List.of("treatment"))).build(),
        WrapperOptions.defaults(), run);
Results constrainedSummary = constrained.summaryValues();
Matrix constrainedEstimates = constrainedSummary.matrix("estimates");
int all = (int) constrainedSummary.scalar("num_units"), treatedToo = (int) constrainedSummary.scalar("num_treated");
int[] constrainedCounts = {all, treatedToo, all - treatedToo};
System.out.println("  estimand estimate        sd    lower    upper   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%d %8s %8s %9s %8s %8s %3d%n", i + 1, List.of("ATE", "ATT", "ATC").get(i), Report.signif(constrainedEstimates.get(i, 0), 7),
            Report.signif(constrainedEstimates.get(i, 1), 7), Report.signif(constrainedEstimates.get(i, 2), 7),
            Report.signif(constrainedEstimates.get(i, 3), 7), constrainedCounts[i]);
}
```

```text
  estimand estimate        sd    lower    upper   n
1      ATE 1.454538 0.1076921 1.247077 1.678727 500
2      ATT 1.454538 0.1076921 1.247077 1.678727 247
3      ATC 1.454538 0.1076921 1.247077 1.678727 253
```

The individual effects are all the same:

<!-- R: 4602 -->
```java
double[] cate = constrained.fitResults().get("cate_mean");
System.out.println(Report.signif(Arrays.stream(cate).min().orElseThrow(), 7) + " " + Report.signif(Arrays.stream(cate).max().orElseThrow(), 7));
```

```text
1.454538 1.454538
```

# Calibration and other packages

A Bayesian model should be accurate and its intervals should cover at their stated rate. The `calibration` folder of the package's `git` repository
holds a study that checks both and compares bartMachine with other packages. This section introduces those packages and the design of the study, and
reports its results for version 2.3.0, together with those of smaller studies of the sampler, the tests and the other models.

## The packages compared

The study fits five other general-purpose R packages that implement the model of Chipman, George, and McCulloch (2010):

- BayesTree (Chipman and McCulloch 2016) is the original implementation, by the authors of the method. It does not keep the trees, so the test data
  must be given when the model is built.

- BART (Sparapani, Spanbauer, and McCulloch 2021) covers continuous, binary, categorical and time-to-event outcomes.

- dbarts (Dorie, Chipman, and McCulloch 2026) has a fast C++ sampler that can be updated from R and so embedded in larger Bayesian models.

- stochtree (Herren et al. 2026) supports supervised learning and causal inference, and can start its chains with the fast "grow-from-root" algorithm
  of XBART (He, Yalov, and Hahn 2019).

- flexBART (Deshpande et al. 2026) splits on sets of levels of a categorical predictor instead of on dummy variables (Deshpande 2025).

Packages that fit a different model, such as soft trees, are not part of the study. Linear regression and the random forests of randomForest (Liaw and
Wiener 2002) and ranger (Wright and Ziegler 2017) serve as references from outside BART. The models of *Models built on the fits* and the additions to
the sampler are compared with the functions of BART, dbarts and stochtree for the same models and, for causal effects, with bartCause, which builds on
dbarts, and the causal forests of grf.

Of the other languages for which bartMachine has a package (*Other languages*), we found maintained and released BART packages with an engine of their
own only in Python. Two of them are compared with bartmachine, the Python package of bartMachine:

- bartz (Petrillo 2024) fits the same model with JAX, which compiles it for the processor or for a GPU. The depth of its trees is limited, by default
  to 5.

- pymc-bart (Quiroga et al. 2022) makes BART a component of models written in PyMC, with any likelihood. It samples the trees by particle Gibbs.

## Design

Every BART package used 200 trees and four chains of 250 burn-in iterations and 250 kept draws. bartMachine was fit twice: at its other defaults,
which is what a user gets (and which for binary classification keep 1,500 draws instead of 1,000), and with the model that the other packages fit
(`sparse = FALSE, sample_k = FALSE`). Only the second fit is compared with them, and their priors were set to those of bartMachine wherever an
argument allows it, so that the comparison is of implementations. (Small differences remain, such as the candidate split values and the smallest leaf
that BART allows.) The data were:

- **Simulations** with a known $f$: the Friedman function (also with correlated predictors, many noise predictors, noise whose variance changes with a
  predictor, and heavy-tailed noise), and linear, step and sparse functions, for $n = 250$ and $n = 1{,}000$. There are versions for regression and
  for balanced and imbalanced classification. bartMachine at its defaults was fit to 100 replicates of each setting, and the other BART packages and
  the matched bartMachine to the first 10 of them. The other models have simulations of their own (*The other models*).

- **Real data**, by 10-fold cross-validation: 28 data sets of the repository, the 35 regression tasks of OpenML-CTR23 (Fischer et al. 2023) and 57
  binary classification tasks of PMLB (Olson et al. 2017). The other BART packages were run on the 28 repository data sets only, on 16 of them for
  three or five of the ten folds.

## Results

Unless another source is named, the numbers of this section are from the runs of December 23, 2026 with a development version of 2.3.0 (commit
`a5c75b0`) on GitHub's Linux machines with four cores. Two earlier runs (commits `ee7013c` and `ab89ff4`) gave the same regression, multiclass and
other models' results. Those of `bart_machine_causal` are of December 24 (commit `98d11ae`), with its new default. Every fit of the study keeps 1,000
draws, except that bartMachine at its defaults keeps 1,500 for two classes, as a user gets. With 1,000, as in the earlier runs, these models were as
accurate, but had fewer effective draws.

In the tables, "repository" is the 28 data sets of the package's repository, a number in parentheses is a standard error, and the coverage is that of
95% intervals, in percent. The "former defaults" are those of version 2.2.0 (`sparse = FALSE, sample_k = FALSE`).

### Regression

**Interval coverage.** Prediction intervals cover at their stated rate, in the simulations and on real data, and credible intervals are conservative
(Table 1; but see the warning about one chain in *Credible intervals and prediction intervals*). The coverage is an average over $\boldsymbol{x}$.
When the variance of the noise is not constant, a single $\sigma^2$ cannot be right everywhere: the intervals are too wide where the noise is low and
too narrow where it is high, although the average looks fine. `heteroskedastic = TRUE` repairs this (Table 10).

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

**Table 1.** Coverage of the 95% prediction intervals of $y$ and credible intervals of $f(\boldsymbol{x})$ or $P(Y = 1 \mid \boldsymbol{x})$, in
percent, and convergence, of bartMachine at its defaults with 200 trees. "Sets" are settings of the simulations, with 100 data sets each, or real data
sets, with 10 folds each; the median and the range are over them. The thirds are those of the test data by the size of the noise. $\hat{R}$ and ESS
(effective draws, of 1,000 for regression and 1,500 for two classes) are medians for $f(\boldsymbol{x})$; the last column is the percentage of fits
whose largest $\hat{R}$, over $f(\boldsymbol{x})$, $\sigma^2$ and the number of leaves, is at most 1.1. The standard error of the coverage in one
setting is at most 0.4 points, and in one real data set at most 2.3.

**Accuracy against other BART packages.** With the same model and matched priors the packages are close (Table 2). In the simulations flexBART was
slightly but consistently more accurate than bartMachine, and on the median real data set bartMachine was slightly more accurate than each of the
others. (The 21 sets come from 15 sources; over these, only the difference from BART is clearly more than noise.) The small `cpu` data set, whose
predictors are heavy-tailed, stands apart: there only BART did worse than bartMachine. Split values from a grid (`num_cuts`, *Split values from a
grid*) are worth trying on such data. Follow-up experiments (Table 3) point to the prior of the split values, a part of the model that the settings do
not match. flexBART also allows splits that leave one side without records, which makes its trees effectively smaller; without such splits its
advantage in the simulations with 10 predictors disappeared. On six of the real data sets, all five packages were about as accurate as bartMachine
once their split values were spread evenly over the ranks of the data, as bartMachine's are, instead of over the range of the predictor. Neither prior
is better in general: on six other real sources bartMachine had no clear advantage over flexBART or dbarts. The simulated predictors are uniform, so
there the two are nearly the same. When we made them skewed, bartMachine's error was 9% below dbarts's if $f$ varied evenly over the ranks of the
predictors, and 9% above it if $f$ varied evenly over their range.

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

**Table 2.** Regression: bartMachine and five other BART packages with the same model and matched settings (for bartMachine:
`sparse = FALSE, sample_k = FALSE`). The error ratios are medians over the settings or data sets, and for `cpu` the mean over five folds. RMSE is
against the true $f$ in the simulations (10 data sets per setting) and out-of-sample on the real data (3 to 10 folds). Coverage, times, effective
draws of $f(\boldsymbol{x})$ and memory are medians over the well-specified regression simulations (the last four with $n = 1{,}000$), and $\hat{R}$
is the median over the fits of all regression simulations; the intervals are at 95%. The chains of BayesTree and BART were run one after another, so
compare their CPU seconds, which add up all threads. "% faster" and "% less RAM used" are how much less time or memory bartMachine took, in percent of
the package's.

| RMSE of bartMachine divided by that of | 14 simulations | 6 real data sets |
|---|---|---|
| flexBART | 1.038 (0.004) | 0.986 (0.006) |
| – without padding of the range | 1.007 (0.005) | 0.988 (0.004) |
| – splits between the node's data values only | 1.001 (0.003) | 1.003 (0.004) |
| – predictors replaced by ranks |  | 0.998 (0.001) |
| dbarts |  | 0.981 (0.008) |
| – predictors replaced by ranks |  | 1.000 (0.002) |

**Table 3.** Follow-up experiments on the split values: geometric means of RMSE ratios over the regression simulations with 10 predictors (10 new data
sets each) and over six real data sets without `cpu` (two repeats of five-fold cross-validation), with standard errors over settings or data sets.

**The defaults and other methods.** At its own defaults bartMachine is more accurate than Table 2 shows, because the sparse prior (*Informed prior
information on covariates*) ignores useless predictors: it beat the former defaults in every simulation, by most with 300 predictors (Table 4). (BART
offers a sparse prior too; it was not run.) It beat random forests in every simulation and on most of the OpenML-CTR23 tasks, but was only level with
randomForest on the repository data. It lost to randomForest by most on `forest_fires`, whose response is skewed and about half zeros, and on
`treemodel_high_p`, with as many predictors as records. Where $f$ is linear, least squares is far better and should be used. The built-in handling of
missing values is about as good as mean imputation or better, and best where large responses made values more likely to be missing (*Incorporating
missing data*).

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

**Table 4.** Regression: ratios of RMSEs (below 1: the first is better). The ratio of a simulated setting or a real data set is the mean over its data
sets or folds; the table shows the median, the smallest and the largest of these ratios, and in how many settings or data sets it was below 1.
Simulations: 100 data sets per setting against random forests and least squares, 10 against the former defaults.

### Classification

**Two classes.** The intervals of the probabilities are conservative in balanced and in imbalanced problems (Table 1). With the same model and matched
settings the BART packages are as close as in regression (Table 5), although on the `ionosphere` data bartMachine had the highest Brier score of the
six packages; it is the largest ratio of the repository data for each of them. At its defaults bartMachine beat the probability forest of ranger in
every simulation and on most real data sets. On two PMLB tasks it was no better than predicting the share of each class. The new defaults had a lower
Brier score than the former ones on `ionosphere` and the four letter recognition tasks of the repository, and a higher one on `breastcancer` and
`pima_tr2`, by differences within the noise. In the simulations they made little difference; the largest gains came with few useful predictors and
balanced classes.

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

**Table 5.** Classification with two classes: ratios of Brier scores (below 1: the first is better), with the settings of Table 2. The ratio of a
simulated setting or a real data set is that of the mean scores over its data sets or folds; the table shows the median, the smallest and the largest
of these ratios, and in how many settings or data sets it was below 1. Simulations: 100 data sets per setting against ranger, 10 otherwise.

**More than two classes.** No method of *More than two classes* is best everywhere, and random forests are often better on real data (Table 6). In the
simulations every method beat ranger, by little, and the intervals of the class probabilities were conservative. On the real data the default,
`"probit_independent"`, beat ranger only on `waveform` and `digit_rec`, and lost by most on `glass`, `wine_red` and the 26 letters. It is also the
slowest method; `"sequential"` is the fastest. With `"sequential"` and the model of `BART::mbart`, the two packages had practically the same Brier
scores.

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

**Table 6.** Multiclass Brier score (the sum over the classes of the squared errors of the probabilities, averaged over the records) and seconds per
fit with four chains, of `"sequential"` (seq.), `"probit_independent"` (indep., the default) and `"probit"` at bartMachine's defaults with 200 trees,
and of ranger. `"probit"` was not run with ten or more classes. The simulations have $n = 500$, the real data at most 2,000 records. The standard
error of a Brier score is at most 0.002 in the simulations and 0.025 on the real data. The 95% credible intervals of the class probabilities covered
95.8% to 99.4% in the simulations.

### Packages in Python

This comparison was made entirely in Python: bartmachine (the engine of this package, called from Python), bartz 0.15.0 and pymc-bart 0.14.0 were fit
to the same data, each fit in a process of its own, on GitHub's Linux machines with four cores and no GPU (December 28, 2026, commit `4415b62`; 16 of
the 18 real data sets again the next day, after a correction of the study's code for pymc-bart that changed no result of the other packages). The
functions, sizes and settings of the simulations are those of the main study, with 10 data sets per setting drawn in Python; the real data are 12
regression and 6 classification sets of the repository, on 3 to 10 folds. bartz was given the priors of bartMachine. Those of pymc-bart cannot all be
matched: it sets the standard deviation of its leaf values itself, during the burn-in, and it centers $f$ at the mean of $y$. It was fit twice, with
the trees, chains and iterations of the other packages, and with its own defaults (50 trees, of which a tenth is updated in an iteration, and 1,000
iterations of burn-in and 1,000 kept in each of four chains).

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

**Table 7.** BART packages in Python: bartmachine with the model of the other packages (`sparse=False, sample_k=False`), bartz and pymc-bart, the
latter with the same numbers of trees, chains and iterations (all trees updated in each) and with its defaults. The error ratios are medians over the
settings or data sets. Coverage is the median over the fits of the simulations, for regression the well-specified ones, and $\hat{R}$ that of all
regression simulations; times, memory and effective draws of $f(\boldsymbol{x})$ are medians over the well-specified regression simulations with
$n = 1{,}000$. Seconds are for one fit in a new process, including what the package compiles for the data but not its import; "compiled before" is the
same fit repeated in that process. The last rows are medians of three data sets.

**bartz** has the same model, and it agrees with bartmachine: errors, coverage and convergence are about the same (Table 7). The largest differences
on real data went both ways. On `cpu` the error of bartmachine was 21% higher, as against other packages with a grid of split values (Table 2), and on
`pole` 13% lower. bartmachine was faster at every size, but its lead shrinks as the data grow: a fit with 1,000 rows took bartz 34 times as long, or 9
times once it was compiled, and one with 100,000 rows 2.7 times as long. bartz is made for large data on a GPU, which was not tested here.

**pymc-bart** was more accurate where $f$ is linear, with an error 32% below that of bartmachine for $n = 1{,}000$ (25% below that of its defaults).
The reason is the size of the leaf values: pymc-bart reduces their standard deviation during the burn-in, here to 0.4 of ours. In a follow-up on the
same data, bartmachine was as accurate with that standard deviation, which is $k$ of about 5, and `sample_k=True` closed about 80% of the gap. Such a
large $k$ is no better default: for $n = 250$ it raised the error by about 20% on the Friedman and step functions. `bartMachineCV` has $k = 5$ in its
grid for regression. pymc-bart was also more accurate in telling one letter from the others in `letterrecognition`: there the Brier score of
bartmachine was 10 to 26% higher. The size of the leaf values does not explain this, and we do not know the reason. bartmachine at its defaults was
better than pymc-bart on all four letters. In regression bartmachine was mostly more accurate, most clearly on the real data. With 300 predictors the
credible intervals of $f$ of pymc-bart covered only 80 to 83% of its values, and 59 to 69% at its defaults. It was also by far the slowest and used
the most memory. Its strength lies elsewhere, in likelihoods and models that the other packages do not offer. One correction was needed to compare it.
Version 0.14.0 starts the tree sampler of every chain from the same seed and does not use PyMC's `random_seed` for it. As installed, the four chains
of a classification were copies of one another, so that $\hat{R}$ could not show a lack of convergence. We gave each chain a seed of its own
(`calibration/python_bakeoff/check_seeds.py` shows both).

The defaults of bartmachine were again better than the model compared here, in all 16 settings of the regression simulations.

### The other models

Table 8 compares the models of *Extensions of the model* and *Models built on the fits* with the truth of simulations and with a package that fits the
same kind of model. Their credible intervals mostly cover too much rather than too little. With the same model, bartMachine was about as accurate as
the other packages: clearly better for heavily censored responses and with the variance forest, and at most slightly worse elsewhere. At its defaults
it was clearly more accurate than BART for survival, competing risks and recurrent events, also on the same 10 data sets. The comparisons with other
packages rest on 10 data sets each.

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

**Table 8.** RMSE and coverage in percent of the 95% credible intervals, against the truth of simulations with $n = 500$ (survival and competing risks
300; recurrent events 150 subjects). "Defaults": bartMachine with 200 trees and otherwise its defaults, 100 data sets. "Same model": with the model of
the other package, on the first 10 data sets, as the other package. (For the Bayesian causal forest that is the default model on these 10 data sets.)
The functions are `bartc` of bartCause; `surv.bart`, `crisk.bart`, `pbart` and `abart` of BART; `rbart_vi` of dbarts; and `bcf` and `bart` of
stochtree.

**Causal effects.** The intervals of the average effect cover at about their stated rate over 100 data sets, although the estimates have a small bias
in two of the three simulations (Table 9). Under targeted selection, where treatment is more likely for units with a higher expected response, the
causal forest of grf, which is not a BART model, was strongly biased and its interval nearly always missed. Coverage from 10 data sets says little
more than that. The Bayesian causal forest (*Bayesian causal forests*) estimated the unit effects better than one forest with the treatment as a
predictor, by most when the effect was the same for all units.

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

**Table 9.** Effects of a binary treatment: bias, coverage and mean width of the 95% interval of the average effect, and RMSE and coverage for the
effects of the units, over the number of data sets in the column "Sets". The simulations of the two parts differ; those of the second have targeted
selection. "Same model": bartMachine with the model of bartCause.

**Heteroskedastic BART.** The variance forest repairs the coverage where the noise is largest and improves the estimate of $f$ (Table 10). There is a
price where the noise is constant: with many predictors and few records the RMSE of $f$ was clearly higher than with one $\sigma^2$. On the real
`forestfires` data the intervals were much narrower but covered too little: a variance forest does not make a skewed response normal.

**Censored responses.** Ignoring the censoring gives a large error and intervals of $f$ that miss it half of the time when most responses are
censored. `abart` has a large error in that case too (Table 8). It was biased upward under heavy censoring in every use of it that we tried, while the
two packages agree under light censoring.

**Hurdle model.** It beat a plain model of $y$ in the simulation and on `forest_fires`. But there a plain model of $\log(1 + y)$ did as well, with a
lower absolute error and narrower intervals.

**Random intercepts.** They improve a little on giving the group to the trees as a factor. The intercepts are well estimated, but their variance is
not: it is overestimated, and its interval misses the truth much too often, also with more records. Do not read $\tau^2$ as an estimate of the
between-group variance when there are few groups.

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

**Table 10.** The additions of *Extensions of the model* and the hurdle model against bartMachine without them, all at the defaults with 200 trees.
RMSE is that of $f$ or the mean of $y$ in the simulations and of $y$ on the real data. Coverage is that of the 95% credible intervals of $f$ and
prediction intervals of $y$, also in the third of the data with the most noise, and the width is that of the prediction intervals (for censored
responses on the logarithmic scale). 100 data sets each; 10 folds on the real data. The mean absolute errors on `forest_fires` are 24.9, 13.0 and
19.1, in the order of the rows, and the correlation of the estimated with the true intercepts is 0.973 for $n = 500$ and 0.994 for $n = 2{,}000$.

**Ordinal responses.** The link matters for the intervals (Table 11). With the link that generated the data they are conservative. With the other link
they cover too little, worst in the outer levels, and more data make it worse. The log loss hardly tells the two links apart.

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

**Table 11.** Ordinal responses with four levels: RMSE of the class probabilities, coverage of their 95% credible intervals over all levels and in the
worse covered of the two outer levels, log loss and seconds per fit, over 100 data sets.

### Does the sampler draw from the right posterior?

It does wherever we could check it. Good coverage alone would not show this, so Table 12 compares the draws with known answers, and the engines and
versions with each other:

- **Exact posteriors.** With six records all possible trees can be enumerated and the posterior computed exactly, by code that shares nothing with the
  engine. The configurations checked cover missing data, interaction constraints, the sparse prior, a sampled $k$, grids of cuts, every tree proposal,
  the linear part, random intercepts, censoring, the leaf updates of the second forests and both ordinal links. One of three runs with three trees
  exceeded our limit and a longer one did not, which we take for chance. The checks do find errors: a first version of `change_any_node` failed. Not
  checked in this way are the models with two forests as a whole.

- **Simulation-based calibration.** Data are simulated from the prior, and the rank of the true value among the posterior draws must be uniform. It is
  when the prior is fixed in advance. In practice bartMachine sets its priors from the data, and its default is now the sparse prior, so the prior it
  uses is not the one the data of the approximate check were simulated from; the posterior is then slightly overconfident. Longer chains, more chains
  and other starting trees did not remove a similar excess in an earlier study with the Java engine; fixing the prior did.

- **Versions.** The C++ engine reproduced the Java engine's trees when given its random numbers, and with its own the results of the calibration study
  changed no more than by chance. The exact simulation-based calibration, run with the Java engine, therefore speaks for the model with the former
  defaults in the present one too. The main change since is that of the defaults in version 2.3.0 (Table 4).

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

**Table 12.** Checks of the sampler, and of the engines against each other. "Engine" is the version checked, or the two compared; 1.4.5 has the Java
engine and 2.0.0 the first C++ engine. The "outer fifth" is the lowest and the highest tenth of the ranks.

### Tests and tools for interpretation

**Covariate tests.** `cov_importance_test` keeps its level, and is much weaker for classification than for regression (Table 13): it always found the
predictors tested in regression, but with a binary response made from the same function it often missed the weak one and sometimes the strong one.
With three classes, unordered or ordered, it found the strong one every time.

**Linearity test.** `linearity_test` keeps its level, also when the noise has unequal variances. The test of earlier versions, which permuted the
residuals, did not: one row of the table shows it on the same data, and is the reason for the present null distribution (*Is a linear model enough?*).
A nonlinear part half as large as the noise is always found with $n = 500$, but with $n = 100$ often missed unless it is quadratic, and one a quarter
as large is often missed with $n = 500$ too.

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

**Table 13.** Percentage of data sets in which the tests rejected at the 5% level. `cov_importance_test`: Friedman's function with ten predictors, at
the defaults. `linearity_test`: five predictors, at the defaults; the size of the nonlinear part is the standard deviation of what a linear model
cannot capture, relative to that of the noise. With a nonlinear part as large as the noise the test rejected in at least 96% of the data sets in each
of the five simulations, also with $n = 100$. The former test is that of the runs of December 21 (commit `e29ded5`). The standard error is at most 1.8
points with 200 data sets (2.2 for the former test), 5.0 with 100, 6.7 with 50 and 9.3 with 25.

**Variable selection.** All three rules keep their promises (Table 14). The Local rule's is for each predictor, so with ten useless ones it often
selects at least one. *Variable selection by permutation* discusses why the Global Max rule finds less.

**Checks of the assumptions.** The error rates and power of the tests of constant variance and of independence are in *Constant variance* and
*Independence of the rows*.

**Other tools.** The bands and intervals of the tools cover the truth, and the rankings found the useful predictors and interactions in every data
set. The error of `k_fold_cv` is pessimistic; one reason is that each fold's model sees only four fifths of the records.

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

**Table 14.** Variable selection and the tools for interpretation, in percent, at bartMachine's defaults (200 trees for the intervals). The standard
error of the share of useful predictors found is at most 3.1 points.

### Tuning, convergence and speed

**Tuning.** The new defaults bring much of what tuning used to (Tables 4 and 5). The study tunes the former default model with `bartMachineCV`. That
helped in the regression simulations and on the real classification data, but not on the real regression data or in the classification simulations.
The new defaults, untuned, were better than the tuned former model in most simulations, and about level with it on the real classification data. The
tuned model remained better where $f$ is linear. What tuning adds to the new defaults was not studied.

**Convergence.** No package mixes well at these chain lengths: $\hat{R}$ is far above 1.01 (*Multiple chains*) for each of them (Table 2). With
bartMachine's defaults the effective draws of $f(\boldsymbol{x})$ are few, fewer with more records. Every $\hat{R}$ is below 1.1 in about two thirds
of the fits of the classification simulations and 42% of those of the PMLB tasks, but in few fits of the other data (Table 1). The coverage in that
table was reached with chains like these.

**Speed.** bartMachine was the fastest package, used the least memory and gave the most effective draws per CPU second, ahead of dbarts (Table 2).

### The same results everywhere

The same seed gives the same model, bit for bit, on every platform that we test. GitHub runs these checks regularly (the results are those of December
22, 2026):

- R's tests compare seeded fits with stored results by `identical`, with one and two threads. They passed on Linux, macOS and Windows, on Linux also
  with the development and previous versions of R and with an R built without long doubles.

- The packages of twelve other languages and the C interface reproduced the 60 predictions of a reference model in the last bit, on Linux, macOS and
  Windows (Swift and Erlang: not on Windows). Stata needs a license, so its plugin is tested there with a stand-in for Stata.

- The engine's own tests passed with two compilers, on an ARM processor, and under tools that detect memory errors, undefined behavior and data races.

These checks found real errors during the development of 2.3.0. On Windows the package crashed at the first model with several threads, and results
differed in the last digits because a function of the system's mathematical library rounds incorrectly. Both are corrected.

### Comparison of versions

The change of engine did not change the results (last rows of Table 12). The change of the defaults in version 2.3.0 did, mostly for the better
(Tables 4 and 5).

### Limitations

- The comparisons with other packages in the simulations rest on 10 replicates per setting, so differences of a few percent should not be
  over-interpreted. The other packages were not run on OpenML-CTR23 and PMLB.

- The packages in Python were compared without a GPU, on fewer real data sets than those in R, and on three data sets per size in the study of time.

- The 21 real regression data sets of Table 2 come from only 15 sources (the Boston housing data are in it five times). Counted by source, only the
  difference between bartMachine and BART is clearly more than chance.

- Five of the eight simulated functions of the main study are the Friedman function in some form, and nearly all predictors are uniform. The
  simulations of Table 8 have one or two designs per model.

- All fits of the main study have 200 trees and four chains; the default of bartMachine is 50 trees.

- The study stops with an error only when prediction intervals cover too little or a test rejects too often by more than chance allows for the number
  of settings. All runs used here passed, but so did the earlier run with the former linearity test, which rejected too often with unequal variances:
  passing is weaker evidence than the numbers themselves.

The full tables are in `calibration/REPORT.md`, `calibration/REPORT-extended.md` and `calibration/REPORT-python.md` in the repository. The study is
rerun every month.

# Interoperability

This section shows how models move between the languages, what the package offers to other software that works with its models, and how AI assistants
can use it.

## Other languages

The engine is written in C++ without any other language, and the same engine is in the package of every language of the table in the *Introduction*,
besides a C interface for any other. Each package fits and predicts with it and offers the models of this page: regression, classification with two or
more classes, a linear part and random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian causal forests, quantiles, errors of
any shape, counts, causal effects, survival times, competing risks, recurrent events and responses with many zeros.

All of them read and write the same model file (see *Model persistence across sessions and languages*). A model fitted in one language can therefore
be loaded in any other with nothing lost: the file holds every tree of every kept posterior sample and the draws of $\sigma^2$, and the loaded model
predicts bit for bit as the model that was saved. The engine draws its random numbers in the same way on every platform and for any number of threads,
so the same data, settings and seed give the same model, and the same bytes in the file, in every language. The tests of every package check both
against reference files that all must reproduce exactly.

For instance, the model of *Model persistence across sessions and languages*, which any language can have fitted, is given the first four rows of its
data from a file `x_new.csv`. R's `write.csv` writes 15 significant digits, and so does this code. Every language predicts the same four numbers from
that file. Here the rows are written and read back, and the saved model predicts them:

<!-- R: 5358 -->
```java
Path shared = Files.createTempFile("bart_demo", ".bart"), xNew = Files.createTempFile("x_new", ".csv");
bartMachineIt.bartMachineSave(shared);
Frame four = interTrain.without("y").rows(0, 4);
List<String> csv = new ArrayList<>(List.of(String.join(",", four.names())));
for (int i = 0; i < 4; i++) {
    int row = i;
    csv.add(four.names().stream().map(name -> String.format("%.14e", four.numbers(name)[row])).collect(Collectors.joining(",")));
}
Files.write(xNew, csv);
try (BartModel received = (BartModel) Bart.bartMachineLoad(shared)) { // the file of bart_machine_save, from R or any other language
    System.out.println(Arrays.stream(received.predict(Frame.read(xNew).table())).mapToObj(v -> Report.round(v, 6)).collect(Collectors.joining(" ")));
}
Files.delete(shared);
Files.delete(xNew);
```

```text
11.786411 22.810381 17.655042 4.929971
```



The predictions agree bit for bit when the data agree bit for bit. The file `x_new.csv` has 15 significant digits, so the four numbers differ a little
from those of the saved model above: a value rounded across a split point gives a different prediction, in every language alike.

Nearly every function of R's package has a counterpart in the other languages, under the same name in the style of the language. The few things that
only R has are listed, with the reasons, in `bindings/LANGUAGES.md` of the repository; the one kind of model among them is the experimental soft
splits. The packages, their documentation and this vignette for each language are in the folders of the repository named after the languages, and on
the website, <https://kapelner.github.io/bartMachine/>.

## Other packages

A model keeps its whole posterior: every tree of every kept iteration, and the draws of $\sigma^2$. Besides the functions of the previous sections,
the package gives this posterior in several ways that let other software work with it:

- `bartMachineGetPosterior` returns the posterior draws of $f(\mathbf{x})$ (probabilities for classification), `getSigsqs` the draws of $\sigma^2$,
  and `getVarCountsOverChain` and `getVarPropsOverChain` the number, or proportion, of splits on each predictor in each draw.
- `extractRawNodeData` returns the trees of a posterior draw as their nodes (split predictor, split value, leaf value, number of observations, and so
  on), and `nodePredictionTrainingDataIndices` and `getProjectionWeights` give the training observations in each leaf and the weights of the training
  responses in each prediction.
- `bartMachineSave` writes all of the trees to a file whose layout is documented in `R/inst/model_file_format.md` of the repository.

The draws can be passed to general tools for MCMC. Two visualization packages for R, bartMan (Inglis, Parnell and Hurley 2024) and bartXViz, read the
models of R's package directly and draw their trees, the importance of variables and their interactions, and Shapley values. They need R, so only R's
vignette shows them (<https://kapelner.github.io/bartMachine/articles/bartMachine.html>).

## AI assistants

AI assistants and agents can use bartMachine through the Model Context Protocol (MCP), an open standard by which an assistant calls the functions of a
program. The server `bartmachine-mcp` comes in Python and in JavaScript, and R's package has one too. It is a program that the assistant starts
itself, whatever language you use, for example in Claude Code:

```sh
claude mcp add bartmachine -- uvx bartmachine-mcp
claude mcp add bartmachine -- npx -y bartmachine-mcp
```

One of the two lines is enough: the first needs Python's tool uv, the second Node. The server offers the models of this page, predictions with
intervals, summaries, variable importance and selection, permutation tests, convergence diagnostics, partial dependence, cross-validation, and saving
and loading the model file. The folder `mcp` of the repository has the details. For assistants that write code, the repository has an Agent Skill
(folder `skills/bartmachine`) with tested recipes for the common tasks.

# Discussion

bartMachine implements Bayesian additive regression trees. Its goal is a fast, extensive and user-friendly implementation for a wide range of data
analysts, in the language that they use, and more visibility of BART for a broader audience. We hope to have provided organized, well-documented
open-source code, and we encourage the community to build on it.

The package brings the engine of bartMachine to Java with the same models, the same numbers and the same files as in every other language. Since the
original publication bartMachine has become much faster and has gained several chains with numerical convergence diagnostics, interaction constraints,
reproducible seeding on any number of cores and platforms, an engine in C++ that needs no other software, and a model file that every language reads.
Version 2.2.0 added a sparse prior on the split variables, draws of $k$, starts from good trees, splits on sets of levels and searches for
hyperparameters. Version 2.3.0 made the sparse prior and, for two classes, the draws of $k$ the defaults, and added models for more than two classes,
causal effects, survival and other responses.


## Future work

This section outlines what we plan to add. The versions and their order are a plan and may change; the file `ROADMAP.md` in the repository has the
details and the current state. New models will be optional: unless they are turned on, the engine will keep fitting the model described here.

**Done in version 2.3.0.** Causal effects, survival times, competing risks, recurrent events and responses with many zeros (see *Models built on the
fits*); a linear part with random intercepts, censored and ordinal responses, heteroskedastic BART (Pratola et al. 2020) and Bayesian causal forests
(Hahn, Murray and Carvalho 2020); classification with more than two classes (Kindo, Wang and Peña 2016); quantile BART, errors from a
Dirichlet-process mixture, and log-linear trees for counts and for many classes; and the packages of the other languages.

**Better defaults (2.3.0).** Two options of version 2.2.0 did as well as the old defaults or better on nearly all of 35 simulated and real data sets:
the sparse Dirichlet prior, and for classification the draws of $k$. The study of *Calibration and other packages* confirmed it: they lowered the
error in all of its regression simulations and on most of its real classification data sets, with prediction intervals as well calibrated. So they are
the defaults since version 2.3.0. BART chains mix slowly (see *Multiple chains*), so for version 2.2.0 we also tried proposals that move a split value
a little (Pratola 2016) or draw it in proportion to its likelihood. They mixed better per iteration but not per second. We have no plans for particle
Gibbs samplers (Lakshminarayanan, Roy and Teh 2015): after a start with trees grown from the root (He, Yalov and Hahn 2019; He and Hahn 2023), runs 80
times as long lowered the RMSE by no more than 5%.

**Other kinds of trees (2.4.0).** Soft splits (Linero and Yang 2018), which suit smooth functions better, stay an experimental option of R's package,
the only one of its models that this package does not have.

**GPUs of all major vendors (2.3.0 and later).** Prediction passes every record down every tree of every posterior draw, which suits a graphics
processing unit (GPU). Since version 2.3.0 posterior means, posterior draws and credible intervals can be computed on a GPU. On one that computes in
double precision so can prediction intervals, the class probabilities and partial dependence of multiclass probit models, causal effects and
projection weights. This is off by default: `setBartMachineGpu` with "auto" turns it on, and `bartMachineGpuStatus` says which device was used, or why
it was the CPU. It needs a library that is not part of the package and that the user has to build; the folder `gpu` of the repository has the sources
and instructions. Without the library or a suitable GPU, and for small data, the CPU does the work. The code is written once, in CUDA, the language of
NVIDIA devices, and the compiler AdaptiveCpp translates it for the device that it finds when the program runs (Alpay and Heuveline 2026). We have run
it on an NVIDIA and an Intel device. On an Apple device, which computes in single precision only, we have run only a first version of the prediction
code, and we have not yet run any of it on an AMD device. Tests on these two, and libraries that need not be built by the user, are planned.

Building a model suits a GPU less. The Gibbs sampler updates one tree at a time, and each update needs the residuals left by the one before it, so the
updates of a chain cannot run at the same time. Each is also small: a few passes over the data, which for most data sets take less time than starting
a computation on a GPU. What runs in parallel is whole chains, for which a CPU with several cores is well suited. We measured what a tree update would
cost if only its passes over the data ran on a GPU, and it was not worthwhile, so models are always built on the CPU. For very large data sets a
sampler designed for a GPU reports large gains (Petrillo 2024), and we will examine whether that is worthwhile.

**The packages of the languages (2.4.0).** They offer the models of R's package but for soft splits, with its printed summaries, convergence
diagnostics, node functions and searches for hyperparameters. With version 2.4.0 they are to be published on the registries of the table in the
*Introduction*.

# Replication

bartMachine is released at <https://github.com/kapelner/bartMachine>, under the MIT license (versions of R's package before 1.4.3 were released under
the GPL-3). The results of the original article can be replicated with the scripts in the folder `bart_package_paper` of the repository. The numbers
and figures of this vignette were produced by the same engine as R's, with a seed for every model; the main study of *Calibration and other packages*
was run with a development version of 2.3.0 (commit `a5c75b0`), and the comparison on 35 data sets in *Future work* with the engine of 2.2.0.

# Acknowledgments

We thank Richard Berk, Andreas Buja, Zachary Cohen, Ed George, Alex Goldstein, Shane Jensen, Abba Krieger and Robert DeRubeis for helpful discussions.
We thank Simon Urbanek for his very generous help with the R package rJava, on which the versions of R's package before 2.0 were built. Adam Kapelner
acknowledges support from the National Science Foundation's Graduate Research Fellowship Program.

# References

Ahmadiankalati, M, H Boury, P Subbarao, W Lou, and Z Lu. 2024. "Bayesian Additive Regression Trees for Predicting Childhood Asthma in the CHILD Cohort
Study." *BMC Medical Research Methodology* 24 (1): 262. <https://doi.org/10.1186/s12874-024-02376-2>.

Alam, E, and A R Linero. 2025. "A Unified Bayesian Nonparametric Framework for Ordinal, Survival, and Density Regression Using the Complementary
Log-Log Link." <https://doi.org/10.48550/arXiv.2502.00606>.

Albert, J H, and S Chib. 1993. "<span class="nocase">Bayesian Analysis of Binary and Polychotomous Response Data</span>." *Journal of the American
Statistical Association* 88 (422): 669–79. <https://doi.org/10.1080/01621459.1993.10476321>.

Alpay, A, and V Heuveline. 2026. "AdaptiveCpp Portable CUDA: A SYCL-Compatible CUDA Compiler for CPUs and GPUs from Multiple Vendors." In *Proceedings
of the International Workshop on OpenCL and SYCL*, 1–12. Association for Computing Machinery. <https://doi.org/10.1145/3811257.3811262>.

Asimovic, N, R K Ditlmann, and C Samii. 2024. "Estimating the Effect of Intergroup Contact over Years: Evidence from a Youth Program in Israel."
*Political Science Research and Methods* 12 (3): 475–93. <https://doi.org/10.1017/psrm.2024.8>.

Austin, P C. 2009. "Balance Diagnostics for Comparing the Distribution of Baseline Covariates Between Treatment Groups in Propensity-Score Matched
Samples." *Statistics in Medicine* 28 (25): 3083–3107. <https://doi.org/10.1002/sim.3697>.

Bache, K, and M Lichman. 2013. "UCI Machine Learning Repository." University of California, Irvine, School of Information; Computer
Sciences. <https://archive.ics.uci.edu/ml>.

Bergstra, J, and Y Bengio. 2012. "Random Search for Hyper-Parameter Optimization." *Journal of Machine Learning Research* 13:
281–305. <https://jmlr.org/papers/v13/bergstra12a.html>.

Besag, J, and P Clifford. 1991. "Sequential Monte Carlo p-Values." *Biometrika* 78 (2): 301–4. <https://doi.org/10.1093/biomet/78.2.301>.

Blackman, D, and S Vigna. 2021. "Scrambled Linear Pseudorandom Number Generators." *ACM Transactions on Mathematical Software* 47 (4):
1–32. <https://doi.org/10.1145/3460772>.

Blanchard, S J, T J Noseworthy, E Pancer, and M Poole. 2023. "Extraction of Visual Information to Predict Crowdfunding Success." *Production and
Operations Management* 32 (12): 4172–89. <https://doi.org/10.1111/poms.14083>.

Blattenberger, G, and R Fowles. 2014. "Avalanche Forecasting: Using Bayesian Additive Regression Trees (BART)." In *Demand for Communications Services
– Insights and Perspectives*, 211–27. Springer-Verlag.

Bleich, J, A Kapelner, S T Jensen, and E I George. 2014. "Variable Selection for BART: An Application to Gene Regulation." *The Annals of Applied
Statistics* 8 (3): 1750–81. <https://doi.org/10.1214/14-aoas755>.

Breiman, L. 2001. "Statistical Modeling: The Two Cultures." *Statistical Science* 16 (3): 199–231. <https://doi.org/10.1214/ss/1009213726>.

Chen, H, N Sachdeva, Z Huang, B van der Holst, W Manchester, A Jivani, S Zou, Y Chen, X Huan, and G Toth. 2025. "Decent Estimate of CME Arrival Time
from a Data-Assimilated Ensemble in the Alfvén Wave Solar Atmosphere Model (DECADE-AWSoM)." *Space Weather* 23 (1):
e2024SW004165. <https://doi.org/10.1029/2024sw004165>.

Chen, T, J Lehr, O Lavrova, and M Martinez-Ramon. 2016. "Distribution-Level Peak Load Prediction Based on Bayesian Additive Regression Trees." In
*2016 IEEE Power and Energy Society General Meeting*, 1–5. <https://doi.org/10.1109/pesgm.2016.7741565>.

Chipman, H A, E I George, and R E McCulloch. 2010. "BART: Bayesian Additive Regressive Trees." *The Annals of Applied Statistics* 4 (1):
266–98. <https://doi.org/10.1214/09-aoas285>.

Chipman, H A, and R E McCulloch. 2016. *BayesTree: Bayesian Additive Regression Trees*. <https://CRAN.R-project.org/package=BayesTree>.

Cohen, Z D, T T Kim, H L Van, J J M Dekker, and E Driessen. 2020. "A Demonstration of a Multi-Method Variable Selection Approach for Treatment
Selection: Recommending Cognitive-Behavioral Versus Psychodynamic Therapy for Mild to Moderate Adult Depression." *Psychotherapy Research* 30 (2):
137–50. <https://doi.org/10.1080/10503307.2018.1563312>.

Cowles, M K. 1996. "Accelerating Monte Carlo Markov Chain Convergence for Cumulative-Link Generalized Linear Models." *Statistics and Computing* 6
(2): 101–11. <https://doi.org/10.1007/BF00162520>.

Dagum, L, and R Menon. 1998. "OpenMP: An Industry Standard API for Shared-Memory Programming." *IEEE Computational Science and Engineering* 5 (1):
46–55. <https://doi.org/10.1109/99.660313>.

Damien, P, P Dellaportas, NG Polson, and DA Stephens. 2013. *Bayesian Theory and Applications*. 1st ed. Oxford University Press.

Davidson, R, and E Flachaire. 2008. "The Wild Bootstrap, Tamed at Last." *Journal of Econometrics* 146 (1):
162–69. <https://doi.org/10.1016/j.jeconom.2008.08.003>.

Dehghani, N L, S Zamanian, and A Shafieezadeh. 2021. "Adaptive Network Reliability Analysis: Methodology and Applications to Power Grid." *Reliability
Engineering & System Safety* 216: 107973. <https://doi.org/10.1016/j.ress.2021.107973>.

Deshpande, S K. 2025. "<span class="nocase">flexBART</span>: Flexible Bayesian Regression Trees with Categorical Predictors." *Journal of
Computational and Graphical Statistics* 34 (3): 1117–26. <https://doi.org/10.1080/10618600.2024.2431072>.

Deshpande, S K, G Perrett, R Yee, C Balocchi, and J Hill. 2026. *<span class="nocase">flexBART</span>*. <https://CRAN.R-project.org/package=flexBART>.

Ding, Y, and J S Simonoff. 2010. "<span class="nocase">An Investigation of Missing Data Methods for Classification Trees Applied to Binary Response
Data</span>." *Journal of Machine Learning Research* 11: 131–70.

Dorie, V, H A Chipman, and R E McCulloch. 2026. *<span class="nocase">dbarts</span>: Discrete Bayesian Additive Regression Trees
Sampler*. <https://CRAN.R-project.org/package=dbarts>.

Dorie, V, G Perrett, J L Hill, and B Goodrich. 2022. "Stan and BART for Causal Inference: Estimating Heterogeneous Treatment Effects Using the Power
of Stan and the Flexibility of Machine Learning." *Entropy* 24 (12): 1782. <https://doi.org/10.3390/e24121782>.

Durbin, James, and Geoffrey S. Watson. 1950. "Testing for Serial Correlation in Least Squares Regression. I." *Biometrika* 37 (3/4):
409–28. <https://doi.org/10.2307/2332391>.

Eddelbuettel, D, and R François. 2011. "Rcpp: Seamless R and C++ Integration." *Journal of Statistical Software* 40 (8):
1–18. <https://doi.org/10.18637/jss.v040.i08>.

Eliashberg, J. 2010. "Green-Lighting Movie Scripts: Revenue Forecasting and Risk Management." PhD thesis, University of Pennsylvania.

Fischer, S F, L Harutyunyan, M Feurer, and B Bischl. 2023. "OpenML-CTR23 – a Curated Tabular Regression Benchmarking Suite." In *AutoML Conference
2023 (Workshop)*. <https://www.openml.org/s/353>.

Freedman, D, and D Lane. 1983. "A Nonstochastic Interpretation of Reported Significance Levels." *Journal of Business & Economic Statistics* 1 (4):
292–98. <https://doi.org/10.1080/07350015.1983.10509354>.

Friedman, J H. 1991. "Multivariate Adaptive Regression Splines." *The Annals of Statistics* 19: 1–67. <https://doi.org/10.1214/aos/1176347963>.

———. 2001. "Greedy Function Approximation: A Gradient Boosting Machine." *The Annals of Statistics* 29 (5):
1189–1232. <https://doi.org/10.1214/aos/1013203451>.

———. 2002. "Stochastic Gradient Boosting." *Computational Statistics & Data Analysis* 38 (4): 367–78. <https://doi.org/10.1016/s0167-9473(01)00065-2>.

Gelman, A, J B Carlin, H S Stern, and D B Rubin. 2004. *Bayesian Data Analysis*. 2nd ed. Chapman & Hall / CRC.

Gelman, A, X L Meng, and H Stern. 1996. "Posterior Predictive Assessment of Model Fitness via Realized Discrepancies." *Statistica Sinica* 6 (4):
733–60.

Geman, S, and D Geman. 1984. "Stochastic Relaxation, Gibbs Distributions, and the Bayesian Restoration of Images." *IEEE Transaction on Pattern
Analysis and Machine Intelligence* 6: 721–41. <https://doi.org/10.1109/tpami.1984.4767596>.

George, E, P Laud, B Logan, R McCulloch, and R Sparapani. 2019. "Fully Nonparametric Bayesian Additive Regression Trees." In *Topics in
Identification, Limited Dependent Variables, Partial Observability, Experimentation, and Flexible Modeling: Part b*, 40B:89–110. Advances in
Econometrics. Emerald. <https://doi.org/10.1108/S0731-90532019000040B006>.

Geweke, J. 1992. "Evaluating the Accuracy of Sampling-Based Approaches to the Calculation of Posterior Moments." In *Bayesian Statistics 4*, edited by
J M Bernardo, J O Berger, A P Dawid, and A F M Smith, 169–93. Oxford University Press.

Gneiting, T, F Balabdaoui, and A E Raftery. 2007. "Probabilistic Forecasts, Calibration and Sharpness." *Journal of the Royal Statistical Society B*
69 (2): 243–68. <https://doi.org/10.1111/j.1467-9868.2007.00587.x>.

Goodwin, D J, D A Kane, K Dhakal, K R Covey, C Bettigole, J Hanle, J A Ortega-S., H L Perotto-Baldivieso, W E Fox, and D R Tolleson. 2022. "Can
Low-Cost, Handheld Spectroscopy Tools Coupled with Remote Sensing Accurately Estimate Soil Organic Carbon in Semi-Arid Grazing Lands?" *Soil Systems*
6 (2): 38. <https://doi.org/10.3390/soilsystems6020038>.

Graf, E, C Schmoor, W Sauerbrei, and M Schumacher. 1999. "Assessment and Comparison of Prognostic Classification Schemes for Survival Data."
*Statistics in Medicine* 18 (17–18): 2529–45.

Hahn, P R, J S Murray, and C M Carvalho. 2020. "Bayesian Regression Tree Models for Causal Inference: Regularization, Confounding, and Heterogeneous
Effects (with Discussion)." *Bayesian Analysis* 15 (3): 965–1056. <https://doi.org/10.1214/19-BA1195>.

Harrell, F E, K L Lee, and D B Mark. 1996. "Multivariable Prognostic Models: Issues in Developing Models, Evaluating Assumptions and Adequacy, and
Measuring and Reducing Errors." *Statistics in Medicine* 15 (4): 361–87.

Hastie, T, and R Tibshirani. 2000. "Bayesian Backfitting." *Statistical Science* 15 (3): 196–213. <https://doi.org/10.1214/ss/1009212815>.

Hastings, W K. 1970. "<span class="nocase">Monte Carlo Sampling Methods Using Markov Chains and Their Applications</span>." *Biometrika* 57 (1):
97–109. <https://doi.org/10.2307/2334940>.

He, J, and P R Hahn. 2023. "Stochastic Tree Ensembles for Regularized Nonlinear Regression." *Journal of the American Statistical Association* 118
(541): 551–70. <https://doi.org/10.1080/01621459.2021.1942012>.

He, J, S Yalov, and P R Hahn. 2019. "XBART: Accelerated Bayesian Additive Regression Trees." In *Proceedings of the 22nd International Conference on
Artificial Intelligence and Statistics*, 89:1130–38. Proceedings of Machine Learning Research. <https://proceedings.mlr.press/v89/he19a.html>.

Hemerik, J, J J Goeman, and L Finos. 2020. "Robust Testing in Generalized Linear Models by Sign Flipping Score Contributions." *Journal of the Royal
Statistical Society: Series B* 82 (3): 841–64. <https://doi.org/10.1111/rssb.12369>.

Herren, D, R Hahn, J Murray, C Carvalho, and J He. 2026. *<span class="nocase">stochtree</span>: Stochastic Tree Ensembles (XBART and BART) for
Supervised Learning and Causal Inference*. <https://CRAN.R-project.org/package=stochtree>.

Hill, J L. 2011. "Bayesian Nonparametric Modeling for Causal Inference." *Journal of Computational and Graphical Statistics* 20 (1):
217–40. <https://doi.org/10.1198/jcgs.2010.08162>.

Hill, J, and Y S Su. 2013. "Assessing Lack of Common Support in Causal Inference Using Bayesian Nonparametrics: Implications for Evaluating the Effect
of Breastfeeding on Children's Cognitive Outcomes." *The Annals of Applied Statistics* 7 (3): 1386–1420. <https://doi.org/10.1214/13-AOAS630>.

Inglis, A, A Parnell, and C Hurley. 2024a. *<span class="nocase">bartMan</span>: Create Visualisations for BART
Models*. <https://CRAN.R-project.org/package=bartMan>.

———. 2024b. "Visualisations for Bayesian Additive Regression Trees." *Journal of Data Science, Statistics, and Visualisation* 4 (1).

Jamieson, K, and A Talwalkar. 2016. "Non-Stochastic Best Arm Identification and Hyperparameter Optimization." In *Proceedings of the 19th
International Conference on Artificial Intelligence and Statistics*, 51:240–48. PMLR. <https://proceedings.mlr.press/v51/jamieson16.html>.

Jones, D R, M Schonlau, and W J Welch. 1998. "Efficient Global Optimization of Expensive Black-Box Functions." *Journal of Global Optimization* 13
(4): 455–92. <https://doi.org/10.1023/A:1008306431147>.

Kapelner, A, and J Bleich. 2015. "Prediction with Missing Data via Bayesian Additive Regression Trees." *Canadian Journal of Statistics* 43 (2):
224–39. <https://doi.org/10.1002/cjs.11248>.

———. 2016. "<span class="nocase">bartMachine</span>: Machine Learning with Bayesian Additive Regression Trees." *Journal of Statistical Software* 70
(4): 1–40. <https://doi.org/10.18637/jss.v070.i04>.

Kibler, D F, D W Aha, and M K Albert. 1989. "Instance Based Prediction of Real Valued Attributes." *Computational Intelligence*
5: 51. <https://doi.org/10.1111/j.1467-8640.1989.tb00315.x>.

Kindo, B P, H Wang, T Hanson, and E A Peña. 2016. "Bayesian Quantile Additive Regression Trees." *arXiv Preprint arXiv:1607.02676*.

Kindo, B P, H Wang, and E A Peña. 2016. "Multinomial Probit Bayesian Additive Regression Trees." *Stat* 5 (1):
119–31. <https://doi.org/10.1002/sta4.110>.

Koenker, Roger. 1981. "A Note on Studentizing a Test for Heteroscedasticity." *Journal of Econometrics* 17 (1):
107–12. <https://doi.org/10.1016/0304-4076(81)90062-2>.

Kozumi, H, and G Kobayashi. 2011. "Gibbs Sampling Methods for Bayesian Quantile Regression." *Journal of Statistical Computation and Simulation* 81
(11): 1565–78. <https://doi.org/10.1080/00949655.2010.496117>.

Küfner, B, J W Sakshaug, and S Zins. 2022. "Analysing Establishment Survey Non-Response Using Administrative Data and Machine Learning." *Journal of
the Royal Statistical Society A* 185 (Supplement 2): S310–42. <https://doi.org/10.1111/rssa.12942>.

Lakshminarayanan, B, D M Roy, and Y W Teh. 2015. "Particle Gibbs for Bayesian Additive Regression Trees." In *Proceedings of the 18th International
Conference on Artificial Intelligence and Statistics*, 38:553–61. Proceedings of Machine Learning
Research. <https://proceedings.mlr.press/v38/lakshminarayanan15.html>.

Lee, D, and E Lee. 2026. *<span class="nocase">bartXViz</span>: Visualization of BART and BARP Using
SHAP*. <https://CRAN.R-project.org/package=bartXViz>.

Liaw, A, and M Wiener. 2002. "Classification and Regression by <span class="nocase">randomForest</span>." *R News* 2 (3):
18–22. <https://CRAN.R-project.org/doc/Rnews/>.

Linero, A R. 2018. "Bayesian Regression Trees for High-Dimensional Prediction and Variable Selection." *Journal of the American Statistical
Association* 113 (522): 626–36. <https://doi.org/10.1080/01621459.2016.1264957>.

Linero, A R, D Sinha, and S R Lipsitz. 2020. "Semiparametric Mixed-Scale Models Using Shared Bayesian Forests." *Biometrics* 76 (1):
131–44. <https://doi.org/10.1111/biom.13107>.

Linero, A R, and Y Yang. 2018. "Bayesian Regression Tree Ensembles That Adapt to Smoothness and Sparsity." *Journal of the Royal Statistical Society,
Series B* 80 (5): 1087–1110. <https://doi.org/10.1111/rssb.12293>.

Liu, R Y. 1988. "Bootstrap Procedures Under Some Non-I.I.D. Models." *The Annals of Statistics* 16 (4):
1696–1708. <https://doi.org/10.1214/aos/1176351062>.

Ljung, Greta M., and George E. P. Box. 1978. "On a Measure of Lack of Fit in Time Series Models." *Biometrika* 65 (2):
297–303. <https://doi.org/10.1093/biomet/65.2.297>.

Mammen, E. 1993. "Bootstrap and Wild Bootstrap for High Dimensional Linear Models." *The Annals of Statistics* 21 (1):
255–85. <https://doi.org/10.1214/aos/1176349025>.

McCulloch, R E, N G Polson, and P E Rossi. 2000. "A Bayesian Analysis of the Multinomial Probit Model with Fully Identified Parameters." *Journal of
Econometrics* 99 (1): 173–93. <https://doi.org/10.1016/S0304-4076(00)00034-8>.

Meyer, H, and E Pebesma. 2021. "Predicting into Unknown Space? Estimating the Area of Applicability of Spatial Prediction Models." *Methods in Ecology
and Evolution* 12 (9): 1620–33. <https://doi.org/10.1111/2041-210X.13650>.

Moran, Patrick A. P. 1950. "Notes on Continuous Stochastic Phenomena." *Biometrika* 37 (1/2): 17–23. <https://doi.org/10.2307/2332142>.

Murray, J S. 2021. "Log-Linear Bayesian Additive Regression Trees for Multinomial Logistic and Count Regression Models." *Journal of the American
Statistical Association* 116 (534): 756–69. <https://doi.org/10.1080/01621459.2020.1813587>.

Neyman, J. 1937. "‘Smooth Test' for Goodness of Fit." *Skandinavisk Aktuarietidskrift* 20 (3–4):
149–99. <https://doi.org/10.1080/03461238.1937.10404821>.

Olson, R S, W La Cava, P Orzechowski, R J Urbanowicz, and J H Moore. 2017. "PMLB: A Large Benchmark Suite for Machine Learning Evaluation and
Comparison." *BioData Mining* 10: 36. <https://doi.org/10.1186/s13040-017-0154-4>.

Petrillo, G. 2024. "Very Fast Bayesian Additive Regression Trees on GPU." <https://doi.org/10.48550/arXiv.2410.23244>.

Phipson, B, and G K Smyth. 2010. "Permutation P-Values Should Never Be Zero: Calculating Exact P-Values When Permutations Are Randomly Drawn."
*Statistical Applications in Genetics and Molecular Biology* 9 (1): Article 39. <https://doi.org/10.2202/1544-6115.1585>.

Pratola, M T. 2016. "Efficient Metropolis–Hastings Proposal Mechanisms for Bayesian Regression Tree Models." *Bayesian Analysis* 11 (3):
885–911. <https://doi.org/10.1214/16-BA999>.

Pratola, M T, H A Chipman, E I George, and R E McCulloch. 2020. "Heteroscedastic BART via Multiplicative Regression Trees." *Journal of Computational
and Graphical Statistics* 29 (2): 405–17. <https://doi.org/10.1080/10618600.2019.1677243>.

Pratola, M T, H A Chipman, D Higdon, R E McCulloch, and W Rust. 2013. "Parallel Bayesian Additive Regression Trees." University of Chicago.

Quiroga, M, P G Garay, J M Alonso, J M Loyola, and O A Martin. 2022. "Bayesian Additive Regression Trees for Probabilistic Programming." *arXiv
Preprint*. <https://doi.org/10.48550/arXiv.2206.03619>.

R Core Team. 2016. *R: A Language and Environment for Statistical Computing*. Vienna, Austria: R Foundation for Statistical
Computing. <https://www.R-project.org/>.

Schwartz, M H, A J Ries, A G Georgiadis, and H Kainz. 2024. "Demonstrating the Utility of Instrumented Gait Analysis in the Treatment of Children with
Cerebral Palsy." *PLOS ONE* 19 (4): e0301230. <https://doi.org/10.1371/journal.pone.0301230>.

Sparapani, R A, B R Logan, R E McCulloch, and P W Laud. 2016. "Nonparametric Survival Analysis Using Bayesian Additive Regression Trees (BART)."
*Statistics in Medicine* 35 (16): 2741–53. <https://doi.org/10.1002/sim.6893>.

———. 2020. "Nonparametric Competing Risks Analysis Using Bayesian Additive Regression Trees." *Statistical Methods in Medical Research* 29 (1):
57–77. <https://doi.org/10.1177/0962280218822140>.

Sparapani, R A, L E Rein, S S Tarima, T A Jackson, and J R Meurer. 2020. "Non-Parametric Recurrent Events Analysis with BART and an Application to the
Hospital Admissions of Patients with Diabetes." *Biostatistics* 21 (1): 69–85. <https://doi.org/10.1093/biostatistics/kxy032>.

Sparapani, R, C Spanbauer, and R E McCulloch. 2021. "Nonparametric Machine Learning and Efficient Computation with Bayesian Additive Regression Trees:
The BART R Package." *Journal of Statistical Software* 97 (1): 1–66. <https://doi.org/10.18637/jss.v097.i01>.

Spiegelhalter, D J. 1986. "Probabilistic Prediction in Patient Management and Clinical Trials." *Statistics in Medicine* 5 (5):
421–33. <https://doi.org/10.1002/sim.4780050506>.

Steiner, H E, J B Giles, H K Patterson, J Feng, N El Rouby, K Claudio, L R Marcatto, et al. 2021. "Machine Learning for Prediction of Stable Warfarin
Dose in US Latinos and Latin Americans." *Frontiers in Pharmacology* 12: 749786. <https://doi.org/10.3389/fphar.2021.749786>.

Sun, Q, A Burrell, K Barrett, E Kukavskaya, L Buryak, J Kaduk, and R Baxter. 2021. "Climate Variability May Delay Post-Fire Recovery of Boreal Forest
in Southern Siberia, Russia." *Remote Sensing* 13 (12): 2247. <https://doi.org/10.3390/rs13122247>.

Taddy, M A, R B Gramacy, and N G Polson. 2011. "<span class="nocase">Dynamic Trees for Learning and Design</span>." *Journal of the American
Statistical Association* 106 (493): 109–23. <https://doi.org/10.1198/jasa.2011.ap09769>.

Tan, Y S, O Ronen, T Saarinen, and B Yu. 2024. "On the Computational Efficiency of Bayesian Additive Regression Trees: An Asymptotic
Analysis." <https://doi.org/10.48550/arXiv.2406.19958>.

Touzani, S, J Granderson, D Jump, and D Rebello. 2019. "Evaluation of Methods to Assess the Uncertainty in Estimated Energy Savings." *Energy and
Buildings* 193: 216–25. <https://doi.org/10.1016/j.enbuild.2019.03.041>.

Twala, B, M Jones, and D J Hand. 2008. "<span class="nocase">Good Methods for Coping with Missing Data in Decision Trees</span>." *Pattern Recognition
Letters* 29 (7): 950–56. <https://doi.org/10.1016/j.patrec.2008.01.010>.

Urbanek, S. 2026. *<span class="nocase">rJava</span>: Low-Level R to Java Interface*. <https://doi.org/10.32614/CRAN.package.rJava>.

VanderWeele, T J, and O A Arah. 2011. "Bias Formulas for Sensitivity Analysis of Unmeasured Confounding for General Outcomes, Treatments, and
Confounders." *Epidemiology* 22 (1): 42–52. <https://doi.org/10.1097/EDE.0b013e3181f74493>.

Vehtari, A, A Gelman, and J Gabry. 2017. "Practical Bayesian Model Evaluation Using Leave-One-Out Cross-Validation and WAIC." *Statistics and
Computing* 27 (5): 1413–32. <https://doi.org/10.1007/s11222-016-9696-4>.

Vehtari, A, A Gelman, D Simpson, B Carpenter, and P-C Bürkner. 2021. "Rank-Normalization, Folding, and Localization: An Improved $\widehat{R}$ for
Assessing Convergence of MCMC." *Bayesian Analysis* 16 (2): 667–718. <https://doi.org/10.1214/20-BA1221>.

White, Halbert. 1980. "A Heteroskedasticity-Consistent Covariance Matrix Estimator and a Direct Test for Heteroskedasticity." *Econometrica* 48 (4):
817–38. <https://doi.org/10.2307/1912934>.

Wright, M N, and A Ziegler. 2017. "<span class="nocase">ranger</span>: A Fast Implementation of Random Forests for High Dimensional Data in C++ and
R." *Journal of Statistical Software* 77 (1): 1–17. <https://doi.org/10.18637/jss.v077.i01>.

Wu, C F J. 1986. "Jackknife, Bootstrap and Other Resampling Methods in Regression Analysis." *The Annals of Statistics* 14 (4):
1261–95. <https://doi.org/10.1214/aos/1176350142>.

Xu, Y, J Hogan, M Daniels, R Kantor, and A Mwangi. 2025. "Augmentation Samplers for Multinomial Probit Bayesian Additive Regression Trees." *Journal
of Computational and Graphical Statistics* 34 (2): 498–508. <https://doi.org/10.1080/10618600.2024.2388605>.

Yang, Y, H J Wang, and X He. 2016. "Posterior Inference in Bayesian Quantile Regression with Asymmetric Laplace Likelihood." *International
Statistical Review* 84 (3): 327–44. <https://doi.org/10.1111/insr.12114>.

Zhou, Q, and J Liu. 2008. "Extracting Sequence Features to Predict Protein-DNA Interactions: A Comparative Study." *Nucleic Acids Research* 36 (12):
4137–48. <https://doi.org/10.1093/nar/gkn361>.

<!-- theory part 2 -->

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

<!-- end theory part 2 -->
