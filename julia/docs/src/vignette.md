# The vignette: bartMachine in Julia

This page is the counterpart in Julia of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression
Trees* (Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought
up to date with version 2.2.0). It has the same sections, data, settings and seeds, with Julia's code, outputs and figures. Every example ran when this
page was built, and every number that it prints is compared, while it is built, with the same number printed by R's vignette
(`bindings/vignette/r_outputs.txt` in the repository): the engine is the same, so the numbers are the same, to the digits that R prints. Where the
package has no counterpart of an R function, this page says so; where a few lines of Julia make one, they are shown.

Left out, as they concern R alone: the changes since the original publication, backwards compatibility with the Java versions of bartMachine, the
interoperability with other R packages and the roadmap. The calibration study of R's vignette compares bartMachine with other R packages; it is in
the package's `calibration-report.md`.

# Introduction

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests and boosting in that they rely on an underlying Bayesian probability model
rather than a pure algorithm. bartMachine was written for R; its engine is in C++, and this package, BartMachine.jl, calls the same engine from Julia.
Models are built, and everything computed from them, by the same code as in R: a model with a seed and a number of chains is the same, bit for bit,
in every language.

Installing (see the [home page](index.md)):

```julia
using Pkg
Pkg.add("BartMachine")
```

<!-- theory.md: overview (filled in by docs/make.jl from bindings/vignette/theory.md: do not edit by hand) -->
# Overview of BART

BART is a Bayesian approach to nonparametric function estimation using regression trees. Regression trees rely on recursive binary partitioning of predictor space into a set of hyperrectangles in order to approximate some unknown function $f$. The predictor space has dimension equal to the number of variables, which we denote $p$. Tree-based regression models have an ability to flexibly fit interactions and nonlinearities. Models composed of sums of regression trees have an even greater ability than single trees to capture interactions and non-linearities as well as additive effects in $f$.

BART can be considered a sum-of-trees ensemble, with a novel estimation approach relying on a fully Bayesian probability model. Specifically, the BART model can be expressed as:

$$\begin{aligned}
\boldsymbol{Y}= f(\boldsymbol{X}) + \boldsymbol{\mathcal{E}}\approx \mathcal{T}_{1}^{\mathcal{M}}(\boldsymbol{X}) + \mathcal{T}_{2}^{\mathcal{M}}(\boldsymbol{X}) + \ldots + \mathcal{T}_{m}^{\mathcal{M}}(\boldsymbol{X}) + \boldsymbol{\mathcal{E}}, \quad\quad \boldsymbol{\mathcal{E}}\sim \mathcal{N}_{n}\left(\boldsymbol{0},\,\sigma^2\boldsymbol{I}_n\right),
\end{aligned}\tag{3}$$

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
\end{aligned}\tag{4}$$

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
\end{aligned}\tag{5}$$

proceeds by first proposing a change to the first tree's structure $\mathcal{T}_{}$ which is accepted or rejected via a Metropolis-Hastings step. Note that sampling from the posterior of the tree structure does not depend on the leaf parameters, as they can be analytically integrated out of the computation (see Appendix  *Grow Proposal*). Given the tree structure, samples from the posterior of the $b$ leaf parameters $\mathcal{M}_1 := \left\{\mu_1, \ldots, \mu_b\right\}$ are then drawn. This procedure progresses iteratively for each tree, using the updated set of partial residuals $\boldsymbol{R}_{-j}$. Finally, conditional on the updated set of tree structures and leaf parameters, a draw from the posterior of $\sigma^2$ is made based on the full model residuals $\boldsymbol{\mathcal{E}}:= \boldsymbol{y}- \sum_{t = 1}^m \mathcal{T}_{t}^{\mathcal{M}}(\boldsymbol{X})$.

Within a given terminal node, since both the prior and likelihood are normally distributed, the posterior of each of the leaf parameters in $\mathcal{M}$ is conjugate normal with its mean being a weighted combination of the likelihood and prior parameters (lines $2,~4, \ldots, 2m$ in Equation set (5)). Due to the normal-inverse-gamma conjugacy, the posterior of $\sigma^2$ is inverse gamma as well (line $2m+1$ in Equation set (5)). The complete expressions for these posteriors can be found in Gelman et al. (2004).

Lines $1,~3,\ldots,~2m-1$ in Equation set (5) rely on Metropolis-Hastings draws from the posterior of the tree distributions. These involve introducing small perturbations to the tree structure: growing a terminal node by adding two child nodes, pruning two child nodes (rendering their parent node terminal), or changing a split rule. We denote the three possible tree alterations as: GROW, PRUNE, and CHANGE.[^1] The mathematics associated with the Metropolis-Hastings step are tedious. Appendix *Sampling to Modify Tree Structure* contains the explicit calculations. Once again, over many MCMC iterations, trees evolve to capture the fit left currently unexplained.

Pratola et al. (2013) argue that a CHANGE step is unnecessary for sufficient mixing of the Gibbs sampler. While we too observed this to be true for estimates of the posterior means, we found that omitting CHANGE can negatively impact the variable inclusion proportions (the feature introduced in Section *Variable Importance*). As a result, we implement a modified CHANGE step where we only propose new splits for nodes that are singly internal. These are nodes where both children nodes are terminal nodes (details are given in Appendix *Change Proposal*). After a singly internal node is selected we (1) select a new split attribute from the set of available predictors and (2) select a new split value from the multiset of available values (these two uniform splitting rules were explained in detail previously). We emphasize that the CHANGE step does not alter the tree structure.

All $2m+1$ steps represent a *single* Gibbs iteration. We have observed that generally no more than 1,000 iterations are needed as "burn-in" (the default package setting is 250). See Section *Assumption Checking* for the use of convergence diagnostics. An additional 1,000 iterations are usually sufficient to serve as draws from the posterior for $f(\boldsymbol{x})$. A single predicted value $\hat{f}(\boldsymbol{x})$ can be obtained by taking the average of the posterior values and a quantile estimate can be obtained by computing the appropriate quantile of the posterior values. Additional features of the posterior distribution will be discussed in Section *sec:regression_features*.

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

Next, $\boldsymbol{Z}$ is used as the response vector instead of $\boldsymbol{y}$ in all steps of Equation (5).

Upon obtaining a sufficient number of samples from the posterior, inferences can be made using the posterior distribution of conditional probabilities and classification can be undertaken by applying a threshold to the averages (or another summary) of these posterior probabilities. The relevant classification features of **bartMachine** are discussed in Section *sec:classification_features*.
<!-- end of theory.md -->

# The package in Julia: speed and threads

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options decide this:

- `num_chains`, the number of chains. Each runs its own burn-in of `num_burn_in` iterations and then draws `num_samples / num_chains` (rounded up)
  posterior samples, which are pooled. Without it, there is a chain per thread, as in R, where there is a chain per core unless `num_chains` is set.
- `num_threads`, the number of threads of the engine (by default the number of logical processors). It does not change any result: with a `seed`
  and `num_chains`, a model is the same for every number of threads and on every machine.

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
`num_chains = 4` where R leaves it to the number of cores, and the seeds that R gives. The models whose summary is printed instead have a chain per
thread on four threads (`num_threads = 4`), which is the same model, as R's summary mentions the chains only when they were set. The number of
threads is otherwise whatever the machine allows:

```@example vignette
num_threads = parse(Int, get(ENV, "OMP_NUM_THREADS", string(Sys.CPU_THREADS)))
nothing # hide
```

Every long call can be stopped: Ctrl+C at the REPL, or a [`StopFlag`](@ref) raised by another task. The trees of a model are kept by the engine
and freed with the model; `close(model)` frees them at once. A machine that runs several Julia processes with bartMachine at once should give each of
them a thread or two.

```@setup vignette
# The check of this page: every number that a block prints must equal, as text, the next one of the numbers that the same block of R's vignette
# printed (in order; other numbers of R's output may lie in between). bindings/vignette/r_outputs.txt has R's outputs, a block per code block of the
# vignette, under "##### line N", where N is the line of bartMachine/vignettes/bartMachine.Rnw.
using BartMachine, Printf
const ROOT = normpath(joinpath(pkgdir(BartMachine), "..", "bindings", "vignette"))
const R_OUTPUTS = read(joinpath(ROOT, "r_outputs.txt"), String)
function r_tokens(line)
    # a line may have a header without code too (the file lists the blocks again): the block is the header followed by code and outputs
    m = match(Regex("^##### line $line \\([^\\n]*\\n(?:(?!^##### line ).)*?\\n----- now\\n(.*?)(?=^##### line |\\z)", "ms"), R_OUTPUTS)
    m === nothing && error("r_outputs.txt has no block at line $line")
    number_tokens(mask_build_time(m.captures[1]))
end
# the time of a summary's "built in X secs", which differs from run to run
mask_build_time(text) = replace(text, r"built in [0-9.]+ (secs|mins)" => "built in TIME")
# numbers, without the indices of R's vectors and matrices ([1], [1,]) and without the digits in names (X1, M_bore, 3-element)
number_tokens(text) = [m.match for m in eachmatch(r"(?<![\w.\-])-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?(?![\w.\-\]])", replace(text, r"\[\d*,?\d*\]" => " "))]
function r_check(lines, text)
    r = reduce(vcat, [r_tokens(l) for l in lines]; init = String[])
    position = 0
    for t in number_tokens(mask_build_time(text))
        next = findnext(==(t), r, position + 1)
        next === nothing && error("$t is not among R's numbers $(r[position+1:end]) (R's vignette, line $(lines))")
        position = next
    end
    return nothing
end
r_check(line::Integer, text) = r_check([line], text)
```

# Features for regression

We illustrate the package with real and simulated data, first for regression. The data of R's vignette are in the repository as CSV files
(`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that every language reads the same numbers); those that R
simulates were drawn there with R's random numbers, which no other language has. This function reads them into a named tuple of columns. A column
whose values are all numbers is numeric, with `NaN` for an empty field; the others are factors, with `missing` for an empty field:

```@example vignette
function read_csv(path)
    lines = readlines(path)
    names = Symbol.(strip.(split(lines[1], ','), '"'))
    fields = [strip.(split(line, ','), '"') for line in lines[2:end]]
    column(j) = (texts = [f[j] for f in fields];
        all(t -> isempty(t) || tryparse(Float64, t) !== nothing, texts) ?
            [isempty(t) ? NaN : parse(Float64, t) for t in texts] :
            Union{Missing, String}[isempty(t) ? missing : String(t) for t in texts])
    return NamedTuple{Tuple(names)}(Tuple(column(j) for j in eachindex(names)))
end
data_dir = joinpath(pkgdir(BartMachine), "..", "bindings", "vignette", "data")
nothing # hide
```

The following sections use a dataset of $n = 201$ automobiles from the UCI Machine Learning Repository, which is included in the R package: the goal
is to predict each automobile's log price from 24 features (the car company was dropped, two nominal features were made numbers, and the price was
logged). We first leave out the 41 rows with missing values, as R's `na.omit()` does, and separate the predictors from the response:

```@example vignette
automobile = read_csv(joinpath(data_dir, "automobile.csv"))
is_complete(i) = !any(c -> c[i] === missing || (c[i] isa Float64 && isnan(c[i])), automobile)
complete = filter(is_complete, 1:201)
X = Base.structdiff(map(c -> c[complete], automobile), NamedTuple{(:log_price,)})
y = automobile.log_price[complete]
(length(y), length(X))
```

The levels of a factor are those that its values have, sorted by their bytes. After leaving out rows, a factor may lose levels: R drops them as well,
so that the model has 41 features, as in R.

## Model building

The default hyperparameters follow Chipman, George and McCulloch (2010): $m = 50$ trees, $\alpha = 0.95$, $\beta = 2$, $k = 2$, $q = 0.9$, $\nu = 3$,
and GROW / PRUNE / CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally
important *a priori*. A default model:

```@example vignette
bart_machine = fit(BartModel, X, y; seed = 1, num_threads = 4)
nothing # hide
```

The model is for regression because `y` is numbers. The REPL shows R's summary of a model (what R prints for `bart_machine`), line for line;
[`summary_text`](@ref) gives it as a string:

```@example vignette
text = summary_text(bart_machine)
print(text)
r_check(599, text) # hide
```

Line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to
build the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of $\sigma^2$ is
based, line 7 the model's estimate of $\sigma^2$, the average of its draws, and line 8 the split $\hat{R}$ of those draws across the four chains:
values above 1.01 suggest that the chains have not converged to the same distribution (see *Multiple chains and convergence diagnostics* below). Then
come in-sample statistics and tests of the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal
residuals call for caution with what relies on the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. The package's `cross_validate` gives the out-of-fold predictions of $k$-fold
cross-validation; R's `k_fold_cv` adds the errors, which are a few lines here. The folds are drawn from the seed, as in R. For regression, the
models of the folds have one chain each, as in R:

```@example vignette
function k_fold_cv(X, y; k_folds = 5, options...)
    y_hat = cross_validate(X, y; folds = k_folds, num_threads, options...).predictions[:, 1]
    e = regression_errors(y, y_hat)   # as R's k_fold_cv computes them
    return (L1_err = e.L1, L2_err = e.L2, rmse = e.rmse, PseudoRsq = e.pseudo_rsq)
end
r7(x) = map(v -> round(v; sigdigits = 7), x)   # as R prints numbers
text = repr(r7(k_fold_cv(X, y; k_folds = 10, seed = 1, num_chains = 1)))
println(text)
r_check(651, text) # hide
```

The pseudo-$R^2$ is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller).

How does the number of trees $m$ change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to
5,000 and 200 random splits of the data, which takes about an hour on ten cores. The package has the same function; this page does not run it:

```julia
rmses = rmse_by_num_trees(X, y; tree_counts = [5, 10, 20, 30, 40, 50, 100, 200, 500, 1000, 2000, 5000], num_replicates = 200,
    holdout_share = 0.3, seed = 1, num_chains = 4, num_threads)
plot_rmse_by_num_trees(rmses)
```

In R's figure the error falls quickly up to about $m = 50$ and only slowly after that: with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation:
by default $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$. The package's `cross_validate` takes
the grid, as a list of its points; the rest is a few lines. The grid has R's order, in which $m$ changes fastest, as ties go to the first point; the
models of the folds have one chain, the final model four. Grid points that differ only in $(\nu, q)$ share the models of their folds, whose draws are
reweighted by the ratio of the priors of $\sigma^2$, as in R:

```@example vignette
rmse(prediction, y) = regression_errors(y, prediction).rmse   # as R computes it
function fit_cv(X, y; seed, num_trees_cvs = [50, 200], k_cvs = [2, 3, 5], nu_q_cvs = [(3, 0.9), (3, 0.99), (10, 0.75)],
        alpha_cvs = [0.95], k_folds = 5)
    grid = vec([(num_trees = m, nu = nu_q[1], q = nu_q[2], k = k, alpha = alpha)
                for m in num_trees_cvs, nu_q in nu_q_cvs, k in k_cvs, alpha in alpha_cvs])
    cv = cross_validate(X, y; grid, folds = k_folds, seed, num_chains = 1, num_threads)
    oos_error = [rmse(cv.predictions[:, g], y) for g in eachindex(grid)]
    best = grid[argmin(oos_error)]
    model = fit(BartModel, X, y; best..., seed, num_chains = 4, num_threads)
    return (; model, best, grid, oos_error)
end
bart_machine_cv = fit_cv(X, y; seed = 1)
best = bart_machine_cv.best
text = "bartMachine CV win: k: $(best.k) nu, q: $(best.nu), $(best.q) m: $(best.num_trees)"
println(text)
r_check(737, text) # hide
```

The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):

```@example vignette
text = repr(r7(k_fold_cv(X, y; k_folds = 10, k = 2, nu = 3, q = 0.99, num_trees = 200, seed = 1, num_chains = 1)))
println(text)
r_check(761, text) # hide
```

The hyperparameter $\alpha$ of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5,
which favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of $\alpha$ shows that the default wins:

```@example vignette
# as R prints a vector: with the same decimals for all, as many as one of them needs for 7 significant digits
function r_vector(values)
    function decimals(v)
        d = max(0, 6 - floor(Int, log10(abs(v))))
        d == 0 ? 0 : length(rstrip(split(@sprintf("%.*f", d, v), '.')[2], '0'))
    end
    d = maximum(decimals, values)
    return join((@sprintf("%.*f", d, v) for v in values), " ")
end
with_alpha = fit_cv(X, y; alpha_cvs = [0.5, 0.95], seed = 1)
lowest(a) = minimum(with_alpha.oos_error[[p.alpha == a for p in with_alpha.grid]])
text = "      0.5      0.95\n" * r_vector([lowest(0.5), lowest(0.95)])
println(text)
r_check(776, text) # hide
```

R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = true` draws $k$ along with the trees, so that one model averages over it. The package has the option `sample_k`, but not the searches.

Predictions are made with `predict`. For the first seven automobiles (`r_vector`, above, writes them as R does):

```@example vignette
text = r_vector(predict(bart_machine_cv.model, map(c -> c[1:7], X)))
println(text)
r_check(828, text) # hide
```

## Assumption checking

Whether the noise has mean zero is the $t$-test of R's summary. Normality and heteroskedasticity can be seen in a QQ-plot of the residuals and in a
plot of the residuals against the fitted values; the title of the first has the $p$ value of the Shapiro-Wilk test:

```@example vignette
fitted_cv = predict(bart_machine_cv.model, X)
plot_residuals_qq(y .- fitted_cv)
```

```@example vignette
plot_residuals(fitted_cv, y .- fitted_cv)
```

The Shapiro-Wilk test just rejects normality at the 5% level ($p = 0.049$); the QQ-plot shows a mild departure, mostly in the lower tail, and the residual
plot shows little evidence of heteroskedasticity.

The package can also check an assumption of the *linear* model: that the response is a linear function of the predictors. R's `linearity_test`
fits a linear model, builds a model of its residuals and runs the test of all covariates (see *Variable effects*) on it: if the residuals can be
predicted from the predictors, the relationship is not linear. In Julia, with the model matrix from above:

```@example vignette
using LinearAlgebra
function model_matrix(X; missing_indicators = false)
    columns = Vector{Float64}[]
    for c in X
        if eltype(c) <: Union{Missing, AbstractString}
            for level in sort(unique(skipmissing(c)); by = codeunits)
                push!(columns, [v === missing ? NaN : Float64(v == level) for v in c])
            end
        else
            push!(columns, Float64.(c))
        end
    end
    if missing_indicators
        for c in X
            gone = [v === missing || (v isa Float64 && isnan(v)) for v in c]
            any(gone) && push!(columns, Float64.(gone))
        end
    end
    impute(c) = (m = sum(filter(!isnan, c)) / count(!isnan, c); [isnan(v) ? m : v for v in c])
    return hcat(ones(length(columns[1])), impute.(columns)...)
end
function linearity_test(X, y; options...)
    A = model_matrix(X)
    residuals = y - A * (qr(A, ColumnNorm()) \ y)
    return permutation_test(X, residuals; num_permutations = 100, num_threads, options...)
end
text = string(r7(linearity_test(X, y; seed = 1, num_chains = 4).p_value))
println(text)
r_check(891, text) # hide
```

None of the 100 models built on permuted residuals predicted them as well as the model of the actual residuals, which gives the smallest $p$ value
possible with 100 permutations, $1/101 < 0.01$: a linear model misses part of the relationship between the features and the log price.

BART also needs its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots; the package has each of them. The draws of
$\sigma^2$ by iteration (the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band):

```@example vignette
plot_sigsqs(bart_machine_cv.model)
```

The share of accepted Metropolis-Hastings proposals in each iteration, a color per chain:

```@example vignette
plot_acceptance(bart_machine_cv.model)
```

The average number of nodes and the average depth of the trees in each kept draw:

```@example vignette
plot_tree_num_nodes(bart_machine_cv.model)
```

```@example vignette
plot_tree_depths(bart_machine_cv.model)
```

Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare the chains are the subject of
the next section.

## Multiple chains and convergence diagnostics

The argument `num_chains` sets the number of chains. Each has its own burn-in of `num_burn_in` iterations and draws `num_samples / num_chains`
(rounded up) samples, which are pooled. With `dispersed_starts = true`, each chain starts from trees drawn from the tree prior instead of from stumps,
so that the chains start in different places. When the training set is large, several chains with fewer draws each are better than one long chain
(Tan and Roy 2024).

We illustrate with the Friedman function (equation (6) below) with $n = 500$ and $p = 10$ predictors, five of which are noise. `convergence` gives the
rank-normalized split $\hat{R}$ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the draws of $\sigma^2$:

```@example vignette
friedman = read_csv(joinpath(data_dir, "friedman_chains.csv"))
X_fr, y_fr = Base.structdiff(friedman, NamedTuple{(:y,)}), friedman.y
bart_machine_fr = fit(BartModel, X_fr, y_fr; num_chains = 4, dispersed_starts = true, seed = 1, num_threads)
c = convergence(bart_machine_fr)
text = @sprintf("sigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f", c.rhat, c.ess_bulk, c.ess_tail)
println(text)
r_check(972, text) # hide
```

R's `bart_machine_convergence_diagnostics` reports the same for the number of leaves and for the posterior draws of $f(\mathbf{x})$ at 50 training
rows, and Geweke's $z$-scores of every chain. The package computes these diagnostics for $\sigma^2$ only (for classification, for the number of leaves),
so the rest is left out here.

Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. A longer burn-in and longer chains are the
remedy. The plot of the draws of $\sigma^2$ shows their slow descent in the first chain:

```@example vignette
plot_sigsqs(bart_machine_fr)
```

Successive draws of a chain are strongly autocorrelated. With `thin = 20`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain:

```@example vignette
bart_machine_thin = fit(BartModel, X_fr, y_fr; num_chains = 4, dispersed_starts = true, thin = 20, seed = 1, num_threads)
c = convergence(bart_machine_thin)
text = @sprintf("sigsq  rhat %.2f  ess_bulk %.2f  ess_tail %.2f", c.rhat, c.ess_bulk, c.ess_tail)
println(text)
r_check(1086, text) # hide
```

$\hat{R}$ fell and the effective sample sizes rose, with the same 1,000 draws, but the chains still do not agree fully: thinning does not replace a
longer burn-in. With `num_warm_start = 5`, the first 5 burn-in iterations instead draw every tree from the root down, scoring the split values of
all predictors (He and Hahn 2023), which can be a much faster way to a good start.

## Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of $f(\mathbf{x})$, and their quantiles are
*credible intervals* for the conditional expectation of $y$. *Prediction intervals* for a new response add the noise: given a posterior sample, a new
response is normal around its prediction with that sample's $\sigma^2$, so the posterior predictive distribution is a mixture of as many normal
distributions as there are samples, and the interval has its quantiles as ends. For the 100th automobile:

```@example vignette
row_100 = map(c -> c[100:100], X)
fixed(x, digits) = @sprintf("%.*f", digits, x)   # as R prints the numbers of a matrix
# as R's format() prints a column: rounded to `digits` decimals or, with `significant`, to so many significant digits, and every value with the
# decimals that the value needing most of them needs; a matrix is printed a column at a time
function r_column(values, digits; significant = false)
    rounded = significant ? round.(values; sigdigits = digits) : round.(values; digits)
    decimals = maximum(v -> (s = string(v); occursin('.', s) && !endswith(s, ".0") ? length(split(s, '.')[2]) : 0), rounded)
    return [@sprintf("%.*f", decimals, significant ? v : r) for (v, r) in zip(values, rounded)]
end
function by_rows(m, digits)
    columns = [r_column(m[:, j], digits) for j in axes(m, 2)]
    return join((join((c[i] for c in columns), " ") for i in axes(m, 1)), "\n")
end
text = by_rows(credible_intervals(bart_machine_cv.model, row_100; conf_level = 0.95), 2)
println(text)
r_check(1136, text) # hide
```

```@example vignette
text = by_rows(prediction_intervals(bart_machine_cv.model, row_100; conf_level = 0.95), 2)
println(text)
r_check(1144, text) # hide
```

Both functions return a matrix with a row per row of the data, holding the lower and upper ends. The prediction interval is wider, as it has the
noise too. `posterior` returns the draws themselves, a row per row of the data and a column per draw, from which any posterior summary can be computed.

How often do the intervals contain their target? When $f$ is known this can be checked: a credible interval should be compared with the true
$f(\mathbf{x})$, a prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and
10,000 new observations (drawn by R with `set.seed(13)`):

```@example vignette
test = read_csv(joinpath(data_dir, "friedman_intervals_test.csv"))
X_test, f_test, y_test = Base.structdiff(test, NamedTuple{(:y, :f)}), test.f, test.y
ci = credible_intervals(bart_machine_fr, X_test)
text = string(count(ci[:, 1] .<= f_test .<= ci[:, 2]) / 10_000)
println(text)
r_check(1182, text) # hide
```

```@example vignette
pred = prediction_intervals(bart_machine_fr, X_test)
text = string(count(pred[:, 1] .<= y_test .<= pred[:, 2]) / 10_000)
println(text)
r_check(1189, text) # hide
```

The 95% credible intervals contain the true $f(\mathbf{x})$ for 97.33% of the new observations, and the 95% prediction intervals contain the new
response for 97.05%. The plots show the first 500 of them, against the true $f(\mathbf{x})$ and against $y$:

```@example vignette
shown = 1:500
y_hat_test = predict(bart_machine_fr, X_test)
plot_y_vs_yhat(f_test[shown], y_hat_test[shown]; intervals = ci[shown, :], kind = :credible, in_sample = false)
```

```@example vignette
plot_y_vs_yhat(y_test[shown], y_hat_test[shown]; intervals = pred[shown, :], kind = :prediction, in_sample = false)
```

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets of
the Friedman function, 95% credible intervals from one chain contained the true $f(\mathbf{x})$ only 89% of the time for $n = 250$ and 85% for
$n = 1{,}000$; with `num_chains = 4` and the same number of draws, 97% for both. In R a model has one chain per core unless `num_chains` is set; in
this package one per thread. Set `num_chains = 4` or more whenever intervals matter.

## Variable importance

Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's `investigate_var_importance` averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). The package's `replicate_inclusion` builds those models, and `plot_var_importance`
draws the averages with 95% confidence intervals:

```@example vignette
cv_settings = (k = best.k, nu = best.nu, q = best.q, seed = 1, num_chains = 4, num_threads)
inclusion = replicate_inclusion(X, y; num_replicates = 20, num_trees = 20, cv_settings...)
plot_var_importance(inclusion)
```

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. With `count_trees = true`
the function counts instead, for each predictor, the trees that use it in at least one splitting rule, so that a predictor that a tree splits on
many times (to fit a nonlinear effect, say) counts once:

```@example vignette
by_trees = replicate_inclusion(X, y; num_replicates = 5, num_trees = 20, count_trees = true, cv_settings...)
top = sortperm(by_trees.mean; rev = true)[1:5]
text = join(by_trees.features[top], " ") * "\n" * join(round.(by_trees.mean[top]; digits = 3), " ")
println(text)
r_check(1312, text) # hide
```

`split_counts(model)` gives the number of splits on each feature in each posterior draw, and `inclusion_proportions(model)` their shares.

## Variable effects

Does $x_j$ affect the response, controlling for the other variables? We record the pseudo-$R^2$ of the model, then permute the column of $x_j$, which
destroys any relationship between $x_j$ and $y$, build a model of the permuted data and record its "null" pseudo-$R^2$, and repeat. The $p$ value is
the share of the models, the null ones and the model itself, whose pseudo-$R^2$ is at least as large: if $b$ of $B$ null samples are, $p = (b + 1) /
(B + 1)$, which is never zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a set of
covariates, the rows of their columns are permuted together, which keeps the relations between them; to test all covariates, the response is
permuted instead. The models of the null samples have the settings of the model, including its number of chains.

```@example vignette
cov_test(columns) = permutation_test(X, y; columns, num_permutations = 100, num_trees = best.num_trees, cv_settings...)
width = cov_test(["width"])
body_style = cov_test(["body_style"])
top_10 = cov_test(["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"])
omnibus = cov_test(String[])
text = join(("p_val =  $(r7(t.p_value))" for t in (width, body_style, top_10, omnibus)), "\n")
println(text)
r_check(1415, text) # hide
```

`body_style` is a factor: its indicators are permuted together. Neither `width` nor `body_style` has a significant effect at the 5% level, and the
ten most split-on variables together have an effect, but not a strong one, although they clearly matter. The reason is the test statistic, the
*in-sample* pseudo-$R^2$: a model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to
the other predictors, can even give the trees more ways to fit the training data. A large $p$ value is therefore no proof that a variable is
useless. The test of all covariates is extremely significant, as it should be. The plots show the null samples and, as a blue line, the model:

```@example vignette
plot_permutation_test(width; num_rows = length(y), title = "bartMachine test for importance of covariate(s): width")
```

```@example vignette
plot_permutation_test(body_style; num_rows = length(y), title = "bartMachine test for importance of covariate(s): body_style")
```

```@example vignette
plot_permutation_test(top_10; num_rows = length(y), title = "bartMachine test for importance of 10 covariates")
```

```@example vignette
plot_permutation_test(omnibus; num_rows = length(y))
```

R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more; the package always builds all the null models.

## Partial dependence

How does $x_j$ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

$$f_j(x_j) = \mathbb{E}_{\mathbf{x}_{-j}}\left[f(x_j, \mathbf{x}_{-j})\right]$$

is estimated by $\hat{f}_j(x_j) = \frac{1}{n} \sum_{i=1}^n \hat{f}(x_j, \mathbf{x}_{-j,i})$, the average prediction over the training data with $x_j$
set to a value. As BART has a posterior distribution, each draw gives such an average, and their quantiles are credible bands. R's `pd_plot` evaluates
it at the 5th, 10th, 20th, ..., 90th and 95th percentiles of the predictor; `quantile` of Julia's `Statistics` computes them as R does:

```@example vignette
using Statistics
function pd_plot(model, X, j)
    values = quantile(filter(!isnan, X[j]), [0.05; 0.1:0.1:0.9; 0.95])
    plot_partial_dependence(values, partial_dependence(model, X, j, values), j; classification = is_classification(model))
end
pd_plot(bart_machine_cv.model, X, :horsepower)
```

```@example vignette
pd_plot(bart_machine_cv.model, X, :stroke)
```

Over most of the range of `horsepower`, the log price is predicted to increase by about 0.17, holding all else constant. `stroke` seemed relatively
unimportant, and its partial dependence is small, yet nonlinear.

## Incorporating missing data

bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): a splitting rule
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. With `missing_indicators = true`,
indicators of the missing values are added to the predictors. A model of all 201 automobiles:

```@example vignette
X_all = Base.structdiff(automobile, NamedTuple{(:log_price,)})
y_all = automobile.log_price
bart_machine_missing = fit(BartModel, X_all, y_all; use_missing_data = true, missing_indicators = true, seed = 1, num_threads = 4)
text = summary_text(bart_machine_missing)
print(text)
r_check(1562, text) # hide
```

The model has the 41 rows with missing values, and $p$ rose from 41 to 50. The nine new predictors are two levels of `engine_location` and
`fuel_system` that only the rows with missing values have, and the indicators of the five predictors with missing values:

```@example vignette
setdiff(feature_names(bart_machine_missing), feature_names(bart_machine))
```

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

```@example vignette
bart_machine = fit(BartModel, X_all, y_all; use_missing_data = true, seed = 1, num_chains = 4, num_threads)
x_star = map(c -> c[20:20], X_all)
text = by_rows(credible_intervals(bart_machine, x_star), 2)
println(text)
r_check(1627, text) # hide
```

```@example vignette
x_star = merge(x_star, (curb_weight = [NaN], symboling = [NaN]))
text = by_rows(credible_intervals(bart_machine, x_star), 2)
println(text)
r_check(1635, text) # hide
```

To impute missing values instead, do so before fitting.

## Variable selection

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the $1 - \alpha$ quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the
null proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by
all predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever
the prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. The models on permuted responses have one chain, at most 250 burn-in
iterations and at least 100 draws, as in R:

```@example vignette
vs = select_variables(X_all, y_all; num_replicates = 10, num_permutations = 100, selection_num_trees = 20, selection_alpha = 0.05,
    use_missing_data = true, seed = 1, num_chains = 1, num_threads)
by_inclusion(names) = sort(names; by = n -> -vs.inclusion[findfirst(==(n), vs.features)])
(local_names = by_inclusion(vs.local_names), global_max = by_inclusion(vs.global_max), global_se = by_inclusion(vs.global_se))
```

The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules:

```@example vignette
plot_variable_selection(vs)
```

How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
(`calibration/inference/var_selection_study.R`, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to $\alpha$ in every setting. This is a property of the rules, not of their
implementation (the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection,
which costs power for weak effects, so the local rule is the one to use when weak effects matter.

Which rule is best depends on how sparse the problem is, which is usually unknown. R's `var_selection_by_permute_cv` chooses the rule by
cross-validation; the package does not have it, and it is more than a few lines, so it is left out.

## Informed prior information on covariates

Prior information about the predictors can be given as weights: covariates believed to matter are then proposed more often for splitting rules. We
demonstrate with the Friedman (1991) function,

$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{6}$$

with 5 predictors that matter and 95 that do not, and $\sigma = 1$: 500 observations for training and 500 for testing (drawn by R with
`set.seed(11)`). We give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

```@example vignette
p, p0 = 5, 95
prior = [fill(10.0, p); fill(1.0, p0)]
train = read_csv(joinpath(data_dir, "friedman_informed_train.csv"))
test = read_csv(joinpath(data_dir, "friedman_informed_test.csv"))
X, y = Base.structdiff(train, NamedTuple{(:y,)}), train.y
Xtest, ytest = Base.structdiff(test, NamedTuple{(:y,)}), test.y
bart_machine = fit(BartModel, X, y; sparse = false, seed = 1, num_chains = 4, num_threads)
bart_machine_informed = fit(BartModel, X, y; cov_prior_vec = prior, sparse = false, seed = 1, num_chains = 4, num_threads)
text = "$(r7(rmse(predict(bart_machine, Xtest), ytest)))\n$(r7(rmse(predict(bart_machine_informed, Xtest), ytest)))"
println(text)
r_check([1811, 1820], text) # hide
```

Both models turn off the sparse prior, which is on by default since bartMachine 2.3.0, so that the weights are the only prior information. A correctly
informed prior improves the predictions substantially. Which predictors matter is often unknown; with `sparse = true` the weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on:

```@example vignette
bart_machine_sparse = fit(BartModel, X, y; sparse = true, seed = 1, num_chains = 4, num_threads)
text = string(r7(rmse(predict(bart_machine_sparse, Xtest), ytest)))
println(text)
r_check(1838, text) # hide
```

In R the posterior means of the weights (`bart_machine_sparse$fit$split_probs`) single out the five predictors that matter; the package does not
return them. By default the weights of the indicators of a factor's levels are divided by the number of levels, so that a factor has the weight of a
numeric column. With `factor_orders = 30`, every factor with more than two levels is represented by 30 numeric predictors instead, each with the
levels in a random order, so that a split separates two random sets of levels.

## Interaction effect detection

Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on $x_j$ we count the rules on
$x_k$ below it, adding the counts of $(j, k)$ and $(k, j)$. Summed over the trees and the posterior draws, and averaged over 25 models, they show which
interactions the model uses. On the Friedman function with 10 covariates (500 observations, drawn by R with `set.seed(12)`):

```@example vignette
train = read_csv(joinpath(data_dir, "friedman_interactions_train.csv"))
X, y = Base.structdiff(train, NamedTuple{(:y,)}), train.y
bart_machine = fit(BartModel, X, y; seed = 1, num_chains = 4, num_threads)
interactions = replicate_interactions(X, y; num_replicates = 25, num_trees = 20, seed = 1, num_chains = 4, num_threads)
plot_interactions(interactions; num_plot = 10)
```

The interaction between $x_1$ and $x_2$ is by far the most important one: the model finds the single true interaction, $\sin(\pi x_1 x_2)$.

## Interaction constraints

`interaction_constraints` restricts which predictors may interact: a list of groups of columns. Below splits on predictors of the groups, a node may
only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A group of one predictor makes its
effect additive. In the Friedman function only $x_1$ and $x_2$ interact, so we allow that interaction alone, and compare with the default model on
1,000 test observations:

```@example vignette
test = read_csv(joinpath(data_dir, "friedman_interactions_test.csv"))
Xtest, ytest = Base.structdiff(test, NamedTuple{(:y,)}), test.y
bart_machine_constrained = fit(BartModel, X, y; interaction_constraints = [["X1", "X2"], ["X3"], ["X4"], ["X5"]], seed = 1, num_chains = 4,
    num_threads)
text = "$(r7(rmse(predict(bart_machine, Xtest), ytest)))\n$(r7(rmse(predict(bart_machine_constrained, Xtest), ytest)))"
println(text)
r_check([1960, 1971], text) # hide
```

The noise predictors $x_6, \ldots, x_{10}$ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed
prior does.

## Split values from a grid

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With `num_cuts` it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with
a linear effect (drawn by R with `set.seed(2)`):

```@example vignette
train = read_csv(joinpath(data_dir, "heavy_tailed_train.csv"))
test = read_csv(joinpath(data_dir, "heavy_tailed_test.csv"))
X_heavy, y_heavy = Base.structdiff(train, NamedTuple{(:y,)}), train.y
bart_machine_default = fit(BartModel, X_heavy, y_heavy; seed = 2, num_chains = 4, num_threads)
bart_machine_grid = fit(BartModel, X_heavy, y_heavy; num_cuts = 100, seed = 2, num_chains = 4, num_threads)
X_heavy_test = Base.structdiff(test, NamedTuple{(:y,)})
text = "$(r7(rmse(predict(bart_machine_default, X_heavy_test), test.y)))\n$(r7(rmse(predict(bart_machine_grid, X_heavy_test), test.y)))"
println(text)
r_check([1997, 2013], text) # hide
```

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was 3%
*higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

## Additions to the sampler

R's vignette goes on with the additions to the sampler of bartMachine 2.3.0: a linear part with random intercepts, censored responses, ordinal
responses, heteroskedastic BART and Bayesian causal forests. The package does not wrap them yet, so they are left out here.

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. [`replicates`](@ref) builds R's 9 models with the options of the
model, and [`average_prediction`](@ref) averages the predictions as R does ([`fit_array`](@ref) builds all 10 at once):

```@example vignette
arr = [bart_machine; replicates(X, y, 9; seed = 1, num_chains = 4, num_threads)]
y_hat_arr = average_prediction(arr, Xtest)
text = string(r7(rmse(y_hat_arr, ytest)))
println(text)
r_check(2285, text) # hide
```

The RMSE is lower than the 1.218 of the single model, at ten times the cost.

## Saving models, and sharing them with other languages

A model is written to a file, or turned into bytes, in the engine's own format, which the packages for every language read alike: R reads it with
`bart_machine_import()`, and a model built here predicts the same in R, Python or Rust. The training data are not in the file, nor the names of the
two classes of a classification model (give them with `set_classes!` after reading).

```@example vignette
bart_machine = fit(BartModel, X, y; seed = 1, num_chains = 4, num_threads)
write("bart_demo.bart", bart_machine)
first_four = map(c -> c[1:4], X)
text = string(r7(filesize("bart_demo.bart") / 1e6), "\n", predict(read("bart_demo.bart", BartModel), first_four) == predict(bart_machine, first_four))
println(text)
r_check(2396, text) # hide
```

In a new Julia session:

```@example vignette
bart_machine = read("bart_demo.bart", BartModel)
text = r_vector(predict(bart_machine, map(c -> c[1:4], X)))
println(text)
r_check(2319, text) # hide
```

R's vignette goes on to move this model between languages: R saves it and writes the first four rows of its data to `x_new.csv` with `write.csv`,
which writes 15 significant digits, and every language predicts from that file the same four numbers, which differ a little from those above because
the rows were rounded. Here the rows are written as `write.csv` writes them, and read back:

```@example vignette
open("x_new.csv", "w") do io
    println(io, join(("\"$name\"" for name in keys(X)), ","))
    for i in 1:4
        println(io, join((@sprintf("%.14e", column[i]) for column in X), ","))
    end
end
text = r_vector(predict(bart_machine, read_csv("x_new.csv")))
println(text)
r_check(3373, text) # hide
```

The functions that need the training data, such as `cross_validate` and `permutation_test`, take it as an argument, so they work with a model that was
read, given the data. What a model that was read does not have is the record of its sampler, which `plot_sigsqs` and `plot_acceptance` need.

## Reproducibility

The `seed` makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
from the seed, so that with `num_chains` a seeded model is the same for any number of threads, and on every platform:

```@example vignette
bm4 = fit(BartModel, X, y; num_chains = 4, seed = 1, num_threads = 4)
bm1 = fit(BartModel, X, y; num_chains = 4, seed = 1, num_threads = 1)
predict(bm4, X) == predict(bm1, X)
```

The seed also decides every random step of the functions that use it: the folds of `cross_validate`, the permutations of `permutation_test` and
`select_variables`, and the models of `replicate_inclusion` and `replicate_interactions`. Calling one of them twice gives the same result; to see how
much a result varies, use another seed. Without a seed, models differ from run to run.

# Features for classification

The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are `Pima.te` of the R package MASS, which is under the GPL, so they are not in the
repository: they are downloaded from the Rdatasets collection the first time, and checked to be the data of R's vignette:

```@example vignette
using Downloads, SHA
function pima_te()
    file = joinpath(data_dir, "downloaded", "Pima.te.csv")
    url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"
    isfile(file) || (mkpath(dirname(file)); Downloads.download(url, file))
    expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
    found = bytes2hex(open(sha256, file))
    found == expected || error("$file (from $url) has the SHA-256 $found, not $expected: these are not the data of R's vignette")
    return Base.structdiff(read_csv(file), NamedTuple{(:rownames,)})
end
pima = pima_te()
X, y = Base.structdiff(pima, NamedTuple{(:type,)}), collect(pima.type)
(length(y), count(==("Yes"), y))
```

A model for classification has the same settings except $q$ and $\nu$, as there is no $\sigma^2$. A response of two classes makes a classification
model; it predicts the probability of the `target` class, which is `"No"` here, as in R, where it is the first level of the factor. For
classification, R's `bartMachineCV` chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted
probability and the 0/1 outcome), over $m \in \{50, 200\}$. Since bartMachine 2.3.0 a model for classification draws $k$ (`sample_k`), so R tries
only $k = 2$, the start of every chain; the models of the folds have four chains here:

```@example vignette
# 1 for the first class, "No", whose probability the model predicts; the Brier score as R computes it
brier(p, y) = classification_errors(Float64.(y .== "No"), p).brier
function fit_cv_classification(X, y; seed, num_trees_cvs = [50, 200], k_cvs = [2], k_folds = 5)
    grid = vec([(num_trees = m, k = k) for m in num_trees_cvs, k in k_cvs])
    cv = cross_validate(X, y; grid, folds = k_folds, target = "No", seed, num_chains = 4, num_threads)
    oos_error = [brier(cv.predictions[:, g], y) for g in eachindex(grid)]
    best = grid[argmin(oos_error)]
    model = fit(BartModel, X, y; target = "No", best..., seed, num_threads = 4)
    return (; model, best, grid, oos_error)
end
pima_cv = fit_cv_classification(X, y; seed = 1)
text = "bartMachine CV win: k: $(@sprintf("%g", pima_cv.best.k)) m: $(pima_cv.best.num_trees)"
println(text)
r_check(2533, text) # hide
```

R's summary of a classification model gives the split $\hat{R}$ of the number of leaves (there is no $\sigma^2$) and the confusion matrix of the
training data, with the error rates of the rows and of the columns. `confusion_matrix` makes the same table of other predictions (the out-of-fold
ones below):

```@example vignette
function confusion_matrix(p, y; rule = 0.5)
    m = classification_errors(Float64.(y .== "No"), p; prob_rule = rule).counts   # the counts of the engine, as R's k_fold_cv
    f(x) = @sprintf("%13.3f", x)
    return """
                   predicted No predicted Yes model errors
        actual No  $(f(m[1, 1]))  $(f(m[1, 2]))  $(f(m[1, 2] / sum(m[1, :])))
        actual Yes $(f(m[2, 1]))  $(f(m[2, 2]))  $(f(m[2, 1] / sum(m[2, :])))
        use errors $(f(m[2, 1] / sum(m[:, 1])))  $(f(m[1, 2] / sum(m[:, 2])))  $(f((m[1, 2] + m[2, 1]) / sum(m)))
        """
end
model = pima_cv.model
text = summary_text(model)
print(text)
r_check(2544, text) # hide
```

The out-of-fold Brier score of each grid point, from the lowest:

```@example vignette
order = sortperm(pima_cv.oos_error)
text = join((@sprintf("%g %d %.4f", pima_cv.grid[g].k, pima_cv.grid[g].num_trees, pima_cv.oos_error[g]) for g in order), "\n")
println(text)
r_check(2571, text) # hide
```

With $k$ drawn in every model, the grid compares only the numbers of trees: 50 trees win on these data, by a little.

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the
threshold does not change the model, only its labels:

```@example vignette
default_model = fit(BartModel, X, y; target = "No", seed = 1, num_threads = 4)
text = summary_text(default_model; prob_rule = 0.7)
print(text)
r_check(2609, text) # hide
```

This lowers the error for "Yes" to 12%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:

```@example vignette
oos = cross_validate(X, y; folds = 10, target = "No", seed = 1, num_chains = 4, num_threads).predictions[:, 1]
oos_errors = classification_errors(Float64.(y .== "No"), oos)   # as R's k_fold_cv computes them
text = confusion_matrix(oos, y) * "\n" * "brier_score $(r7(oos_errors.brier))\nlog_loss $(r7(oos_errors.log_loss))"
println(text)
r_check([2639, 2649], text) # hide
```

Probabilities of "No" and class labels:

```@example vignette
first_two = map(c -> c[1:2], X)
text = join(fixed.(predict(model, first_two), 3), " ")
println(text)
r_check(2670, text) # hide
```

```@example vignette
predict_classes(model, first_two)
```

In the permutation tests of *Variable effects*, the share of misclassified rows takes the place of the pseudo-$R^2$, and the $p$ value is the share
of samples, again counting the model itself, with a *lower or equal* error. For `age`:

```@example vignette
age = permutation_test(X, y; columns = ["age"], num_permutations = 100, target = "No", pima_cv.best..., seed = 1, num_chains = 4, num_threads)
text = "p_val =  $(r7(age.p_value))"
println(text)
r_check(2698, text) # hide
```

```@example vignette
plot_permutation_test(age; num_rows = length(y), classification = true, title = "bartMachine test for importance of covariate(s): age")
```

Its p-value is about 0.01, so its effect is significant at the 5% level. Partial dependence is on the probit scale of the probability of "No", which
falls with glucose roughly linearly:

```@example vignette
pd_plot(model, X, :glu)
```

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

```@example vignette
text = by_rows(credible_intervals(model, first_two), 3)
println(text)
r_check(2746, text) # hide
```

`posterior` returns the draws of the probabilities.

R's vignette then shows a model of three classes, the `iris` data of R, which are not among the data of this vignette; the package has multiclass
classification ([`BartMulticlassModel`](@ref)), but this example is left out.

# Models built on the fits

bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent
events and responses with many zeros. Each takes the covariates as a table, its responses and the options of [`default_options`](@ref) for every
forest it builds and of [`default_wrapper_options`](@ref) for what is its own, and gives a [`BartWrapperModel`](@ref), whose results are named tuples
of vectors and matrices by R's names. Their files are version 3 of the model file, which R reads too. R prints its tables with a common number of
decimals per column, which `r_column` (from the section on intervals) gives; `r_table` writes a table as R prints a data frame:

```@example vignette
function r_table(row_names, columns)
    lines = [join(vcat(lpad("", 9), [lpad(name, 9) for (name, _) in columns]), " ")]
    for (i, row) in enumerate(row_names)
        push!(lines, join(vcat(lpad(row, 9), [lpad(values[i], 9) for (_, values) in columns]), " "))
    end
    return join(lines, "\n")
end
integer(v) = string(round(Int, v))
nothing # hide
```

## Causal effects

A binary treatment $z$ whose effect grows with $x_2$, and a confounder $x_1$ that drives both the treatment and the response (500 rows drawn by R with
`set.seed(1)`, in `data/causal.csv`). The model builds a forest for the outcome, with the treatment and an estimated propensity score as
covariates, and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0.
Rows whose propensity score is far from those of the other group are flagged (the rule `:sd`):

```@example vignette
causal_data = read_csv(joinpath(data_dir, "causal.csv"))
causal = fit_causal((x1 = causal_data.x1, x2 = causal_data.x2), causal_data.z, causal_data.y; seed = 1, num_chains = 4, num_threads)
s = model_summary(causal)
n, treated = s.num_units[1], s.num_treated[1]
counts = integer.([n, treated, n - treated])
text = "n = $(integer(n)) ($(integer(treated)) treated), propensity score as covariate: estimated\n" *
       "overlap rule \"sd\" flags $(integer(s.num_flagged[1])) units\n" *
       r_table(["ATE", "ATT", "ATC"], ["estimate" => r_column(s.estimates[:, 1], 4; significant = true),
           "sd" => r_column(s.estimates[:, 2], 4; significant = true), "lower_95" => r_column(s.estimates[:, 3], 4; significant = true),
           "upper_95" => r_column(s.estimates[:, 4], 4; significant = true), "n" => counts])
println(text)
r_check(2927, text) # hide
```

The effect of the treatment is $1 + x_2$, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits; here
the same table:

```@example vignette
text = r_table(["ATE", "ATT", "ATC"], ["estimate" => r_column(s.estimates[:, 1], 7; significant = true),
    "std.error" => r_column(s.estimates[:, 2], 7; significant = true), "conf.low" => r_column(s.estimates[:, 3], 7; significant = true),
    "conf.high" => r_column(s.estimates[:, 4], 7; significant = true), "n" => counts])
println(text)
r_check(2960, text) # hide
```

[`causal_effects`](@ref) gives the individual effects at new rows, and [`fit_results`](@ref) those at the training rows (`cate_mean`,
`cate_lower`, ...).

## Survival times

The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like
`Pima.te`; as in R, the rows with a missing value in the five columns used are left out, and the event is `status == 2`. The model is a discrete-time
probit model on a grid of 20 times, with the time as a covariate:

```@example vignette
function lung_data()
    file = joinpath(data_dir, "downloaded", "lung.csv")
    url = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"
    isfile(file) || (mkpath(dirname(file)); Downloads.download(url, file))
    expected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
    found = bytes2hex(open(sha256, file))
    found == expected || error("$file (from $url) has the SHA-256 $found, not $expected: these are not the data of R's vignette")
    all_columns = read_csv(file)
    used = (; time = all_columns.time, status = all_columns.status, age = all_columns.age, sex = all_columns.sex, ph_ecog = all_columns[Symbol("ph.ecog")])
    complete = findall(i -> !any(c -> isnan(c[i]), used), eachindex(used.time))
    return map(c -> c[complete], used)
end
lung = lung_data()
X = (age = lung.age, sex = lung.sex, var"ph.ecog" = lung.ph_ecog)
surv = fit_survival(X, lung.time, lung.status .== 2; num_time_points = 20, seed = 1, num_chains = 4, num_threads)
new_patients = (age = [62, 62], sex = [1, 2], var"ph.ecog" = [1, 1])
curves = event_curves(surv, new_patients; horizon = 365)
times = curves.times
text = join(string.(round.(Int, times[1:6])), " ") * "\n" *
       join(("[$i,] " * join(r_column(curves.survival_mean[1:6, i], 3), " ") for i in 1:2), "\n")
println(text)
r_check(3008, text) # hide
```

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:

```@example vignette
text = r_table(["1", "2"], ["estimate" => integer.(curves.median_estimate), "lower" => integer.(curves.median_lower),
    "upper" => integer.(curves.median_upper)])
println(text)
r_check(3023, text) # hide
```

The restricted mean survival time up to 365 days, the expected days alive in the first year:

```@example vignette
text = r_table(["1", "2"], ["estimate" => r_column(curves.rmst_mean, 1), "sd" => r_column(curves.rmst_sd, 1),
    "lower" => r_column(curves.rmst_lower, 1), "upper" => r_column(curves.rmst_upper, 1)])
println(text)
r_check(3031, text) # hide
```

The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the
grid and over the whole grid (the last row):

```@example vignette
as_sex(v) = (; X..., sex = fill(v, length(X.sex)))
hr = hazard_ratio(surv, as_sex(2), as_sex(1))
text = "$(length(times) + 1) average $(r7(hr.mean[end])) $(r7(hr.median[end])) $(r7(hr.lower[end])) $(r7(hr.upper[end]))"
println(text)
r_check(3050, text) # hide
```

Women die at about two thirds of the rate of men.

## Competing risks

With causes 1, ..., C of the event (and 0 for censoring), a forest per cause models the hazard of the cause given that no event has happened; the
cumulative incidence of each cause follows. 400 subjects with two causes whose hazards grow with $x_1$ and $x_2$ (drawn by R with `set.seed(2)`):

```@example vignette
risks_data = read_csv(joinpath(data_dir, "competing_risks.csv"))
risks = fit_competing_risks((x1 = risks_data.x1, x2 = risks_data.x2), risks_data.time, Int.(risks_data.cause); num_time_points = 15, seed = 1,
    num_chains = 4, num_threads)
pred = event_curves(risks, (x1 = [0.9, 0.1], x2 = [0.1, 0.9]))
shown = [5, 10, 15]
text = join((", , event_$c\n\n" * join(r_column(pred.times[shown], 7; significant = true), " ") * "\n" *
             join(("[$i,] " * join(r_column(pred.incidence_mean[shown, (c - 1) * 2 + i], 3), " ") for i in 1:2), "\n") for c in 1:2), "\n\n")
println(text)
r_check(3072, text) # hide
```

## Recurrent events

200 subjects followed for 20 to 60 days, with events whose daily probability grows with $x$ (drawn by R with `set.seed(3)`; the days of the events
are in `data/recurrent_events.csv`). The model is a probit model of the intensity on the person-days, with the time, the number of earlier events
and the time since the last as covariates; the expected numbers of events per subject follow:

```@example vignette
subjects = read_csv(joinpath(data_dir, "recurrent.csv"))
events = read_csv(joinpath(data_dir, "recurrent_events.csv"))
event_times = [events.time[events.subject .== i] for i in eachindex(subjects.x)]
recurrent = fit_recurrent((x = subjects.x,), event_times, subjects.end_time; seed = 1, num_chains = 4, num_threads)
expected = recurrent_events(recurrent, (x = subjects.x,), event_times, subjects.end_time)
first3(v) = r_column(v[1:3], 3)
text = r_table(["1", "2", "3"], ["x" => first3(subjects.x), "end_time" => integer.(subjects.end_time[1:3]),
    "observed" => string.(length.(event_times[1:3])), "estimate" => first3(expected.expected_mean), "sd" => first3(expected.expected_sd),
    "lower" => first3(expected.expected_lower), "upper" => first3(expected.expected_upper)])
println(text)
r_check(3109, text) # hide
```

## Responses with many zeros

A hurdle model: a probit forest for whether the response is positive, and a forest for the positive values, on the log scale by default. 500 rows
whose response is 0 with a probability that falls with $x_1$ (drawn by R with `set.seed(4)`):

```@example vignette
hurdle_data = read_csv(joinpath(data_dir, "hurdle.csv"))
hurdle = fit_hurdle((x1 = hurdle_data.x1, x2 = hurdle_data.x2), hurdle_data.y; seed = 1, num_chains = 4, num_threads)
h = hurdle_predictions(hurdle, (x1 = [0.1, 0.9], x2 = [0.5, 0.5]))
text = r_table(["1", "2"], ["y_hat" => r_column(h.mean, 3), "ci_lower" => r_column(h.lower, 3), "ci_upper" => r_column(h.upper, 3),
    "pi_lower" => r_column(h.pi_lower, 3), "pi_upper" => r_column(h.pi_upper, 3), "prob_zero" => r_column(h.prob_zero, 3),
    "positive_mean" => r_column(h.positive_mean, 3)])
println(text)
r_check(3143, text) # hide
```

The probability of a zero falls from 0.74 to 0.18 between the two rows.

## Prior weights, constraints and missing values

The options of the forests apply to every forest of a model: missing values in the covariates, prior weights and interaction constraints, which may
name the columns that the model adds (here `propensity_score` and `treatment`, numbered after the covariates). 500 rows with a constant effect of 1.5,
of which a quarter miss $x_2$ (drawn by R with `set.seed(5)`); with the treatment in a group of its own, the effect cannot depend on the covariates:

```@example vignette
options_data = read_csv(joinpath(data_dir, "wrapper_options.csv"))
constrained = fit_causal((x1 = options_data.x1, x2 = options_data.x2), options_data.z, options_data.y; use_missing_data = true,
    interaction_constraints = [["x1", "x2", "propensity_score"], ["treatment"]], seed = 1, num_chains = 4, num_threads)
s = model_summary(constrained)
n, treated = s.num_units[1], s.num_treated[1]
text = r_table(["1 ATE", "2 ATT", "3 ATC"], ["estimate" => r_column(s.estimates[:, 1], 7; significant = true),
    "sd" => r_column(s.estimates[:, 2], 7; significant = true), "lower" => r_column(s.estimates[:, 3], 7; significant = true),
    "upper" => r_column(s.estimates[:, 4], 7; significant = true), "n" => integer.([n, treated, n - treated])])
println(text)
r_check(3186, text) # hide
```

The individual effects are all the same:

```@example vignette
text = join(r7(collect(extrema(fit_results(constrained).cate_mean))), " ")
println(text)
r_check(3204, text) # hide
```

# Discussion

BartMachine.jl brings the engine of the R package to Julia, with the same models, the same numbers and the same files. What R adds on top of the
engine is mostly a few lines of Julia, as this page shows; what it does not have yet in this package are the searches for hyperparameters, the
cross-validated choice of a variable selection rule, the diagnostics of convergence beyond $\sigma^2$, the posterior weights of the sparse prior, early
stopping of the permutation tests, and the additions to the sampler of R's version 2.3.0 (a linear part and random intercepts, censored and ordinal
responses, heteroskedastic BART, Bayesian causal forests).

<!-- theory.md: appendix (filled in by docs/make.jl from bindings/vignette/theory.md: do not edit by hand) -->
# Sampling to Modify Tree Structure

This section provides details on the implementation of Equation (5) (steps 1, 3, ..., $2m-1$), the Metropolis-Hastings step for sampling new trees. Recall from Section *Posterior Distribution and Prediction* that trees can be altered via growing new child nodes from an existing terminal node, pruning two terminal nodes such that their parent becomes terminal, or changing the splitting rule in a node.

Below is the Metropolis ratio (Gelman et al. 2004, 291) where the parameter sampled is the tree and the data are the responses unexplained by other trees denoted by $\boldsymbol{R}$. We denote the new, proposal tree with an asterisk and the original tree without the asterisk.

$$\begin{aligned}
r = \frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} \frac{\mathbb{P}\left(\mathcal{T}_{*}~|~\boldsymbol{R}, \sigma^2\right)}{\mathbb{P}\left(\mathcal{T}_{}~|~\boldsymbol{R}, \sigma^2\right)}.
\end{aligned}\tag{9}$$

We accept a draw from the posterior distribution of trees if a draw from a standard uniform distribution is less than the value of $r$. Immediately we note that it is difficult (if not impossible) to calculate the posterior probabilities for the trees themselves. Instead, we employ Bayes' rule,

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{}~|~\boldsymbol{R}, \sigma^2\right) = \frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right) \mathbb{P}\left(\mathcal{T}_{}~|~\sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\sigma^2\right)},
\end{aligned}$$

and plug the result into Equation (9) to obtain:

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
\end{aligned}\tag{10}$$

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

We now find an analytic expression for the node likelihood term. Remember, if the mean in each terminal node, which we denote $\mu_\ell$, was known, then we would have $R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}\,|\, \mu_\ell \sigma^2~~{\buildrel \text{iid} \over \sim}~$ $\mathcal{N}\left(\mu_\ell,\,\sigma^2\right)$. BART requires $\mu_\ell$ to be integrated out, allowing the Gibbs sampler in Equation (5) to avoid dealing with jumping between continuous spaces of varying dimensions (Chipman, George, and McCulloch 2010, 275). Recall that one of the BART model assumptions is a prior on the average value of $\mu \sim \mathcal{N}\left(0,\,\sigma^2_\mu\right)$ and thus,

$$\begin{aligned}
\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) = \int_\mathbb{R}\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\mu_\ell, \sigma^2\right) \mathbb{P}\left(\mu_\ell; \sigma^2_\mu\right) d\mu_\ell,
\end{aligned}$$

which can be shown via completion of the square or convolution to be

$$\begin{aligned}
\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) &=& \frac{1}{\left(2\pi\sigma^2\right)^{n_\ell / 2}} \sqrt{ \frac{\sigma^2}{\sigma^2+ n_\ell \sigma^2_\mu}}  \times \\ 
&& \text{exp}\left(-\frac{1}{2\sigma^2} \left(\sum_{i=1}^{n_\ell} \left(R_{\ell_i} - \bar{R}_\ell\right)^2 - \frac{\bar{R}_\ell^2 n_\ell^2}{n_\ell + \frac{\sigma^2}{\sigma^2_\mu}}+ n_\ell \bar{R}_\ell^2\right)\right), \nonumber
\end{aligned}\tag{11}$$

where $\bar{R}_\ell$ denotes the mean response in the node and $R_{\ell_i}$ denotes the observations $i=1\ldots n_\ell$ in the node.

Since the likelihoods are solely determined by the terminal nodes, the proposal tree differs from the original tree by only the selected node to be grown, denoted by $\ell$, which becomes two children after the GROW step denoted by $\ell_L$ and $\ell_R$. Hence, the likelihood ratio becomes:

$$\begin{aligned}
&& \frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)} = \frac{\mathbb{P}\left(R_{\ell_{L,1}}, \ldots, R_{\ell_{L, n_{\ell,L}}}~|~\sigma^2\right) \mathbb{P}\left(R_{\ell_{R,1}}, \ldots, R_{R,\ell_{n_{\ell,R}}}~|~\sigma^2\right)}{\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right)}.
\end{aligned}\tag{12}$$

Plugging Equation (11) into Equation (12) three times yields the ratio for the GROW step:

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

where $w_2$ denotes the number of singly internal parent nodes which have two terminal children (thus no grandchildren). To transition in the opposite direction, we are obligated to grow from node $\eta$. This is similar to Equation (10) with the growable terminal nodes of the pruned tree: those of the original tree less the child nodes of $\eta$ that are growable, plus $\eta$ itself, which is growable since it has a valid split rule, i.e., $|\mathcal{G}(\mathcal{T}_{*})| = |\mathcal{G}(\mathcal{T}_{})| - g(\eta_L) - g(\eta_R) + 1$:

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

Substituting Equation (11) four times and using some algebra, the following expression is obtained for the ratio:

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
<!-- end of theory.md -->
