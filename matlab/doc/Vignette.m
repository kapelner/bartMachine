%% The vignette: bartMachine in MATLAB and Octave
% This is the counterpart in MATLAB of the vignette of the R package bartMachine, _bartMachine: Machine Learning with Bayesian Additive Regression
% Trees_ (Kapelner and Bleich 2016, Journal of Statistical Software 70(4), <https://doi.org/10.18637/jss.v070.i04 doi:10.18637/jss.v070.i04>, brought
% up to date with version 2.4.0). Please cite that article. It has the same sections, data, settings and seeds, with the code, outputs and figures of
% the toolbox |bartmachine|, for MATLAB and GNU Octave.
%
% This page is a script in MATLAB's publishing markup, |doc/Vignette.m|, which |doc/make_vignette.py| writes from the Markdown of |doc/vignette.src.md|.
% With the folder that holds |+bartmachine| on the path, |publish('Vignette.m')| in MATLAB, run from the folder |doc|, runs every block of code in order
% and makes a page with what they printed and their figures; Octave runs it with |run('Vignette.m')|. |doc/check_vignette.py| runs the script in Octave
% and compares every number that it checks with the same number printed by R's vignette (|bindings/vignette/r_outputs.txt| in the repository): the
% engine is the same, so the numbers are the same. The small functions that the script uses besides the toolbox (to read the CSV files, to summarize a
% model as R's |print| does, and the like) are in |doc/private|.
%
% Copyright (c) 2014 Adam Kapelner, MIT license.
%
% Where the toolbox has no counterpart of an R function, this page says so; where a few lines of MATLAB make one, they are shown. Only what needs R
% itself is left out: how R's package is installed, and the R packages bartMan and bartXViz.

%% Introduction
% Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
% trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
% they rely on an underlying Bayesian probability model rather than a pure algorithm. BART has done well in many simulations and applications, such as
% predicting avalanches on mountain roads (Blattenberger and Fowles 2014), how transcription factors interact with DNA (Zhou and Liu 2008) and the
% revenues of movies (Eliashberg, Hui and Zhang 2010). bartMachine was written for R; its engine is in C++, and this toolbox calls the same engine from
% MATLAB and Octave through a MEX file. Models are built, and everything computed from them, by the same code as in R: a model with a seed and a number
% of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and prediction intervals, plots for
% checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014), informed priors
% on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).
%
% bartMachine is a fast, easy-to-use machine learning package, rich in plots. It uses as many cores as desired: models are built in parallel, and so are
% predictions, cross-validation, variable selection and many other features.
%
% The engine does not depend on any language, and since version 2.3.0 it has a package in fourteen of them, with a C interface for any other. Every
% package gives the same models for the same data, settings and seed, and all of them read and write the same model file, so a model fitted in one
% language can be used in any other (see _Other languages_). The table lists the registry where each package is or will be published. Until then, each
% is installed from its folder of the repository <https://github.com/kapelner/bartMachine>, named after its language. Each package has this vignette on
% the website, <https://kapelner.github.io/bartMachine/>.
%
%   Language        Package                                Registry
%   --------------------------------------------------------------------------------------------
%   R               bartMachine                            CRAN
%   Python          bartmachine                            PyPI
%   JavaScript      bartmachine                            npm
%   MATLAB, Octave  bartmachine                            MATLAB File Exchange, Octave Packages
%   Julia           BartMachine                            the General registry
%   Java            io.github.kapelner:bartmachine         Maven Central
%   Ruby            bartmachine                            RubyGems.org
%   C#              BartMachine                            NuGet
%   Rust            bartmachine                            crates.io
%   Go              github.com/kapelner/bartMachine/go/v2  the Go module proxy
%   PHP             kapelner/bartmachine                   Packagist
%   Stata           bartmachine                            GitHub (net install), SSC later
%   Erlang, Elixir  bartmachine                            Hex
%   Swift           BartMachine                            the Swift Package Index
%
% The toolbox puts that engine behind MATLAB functions, and runs in GNU Octave too. Data are numeric matrices, tables (MATLAB) or structs with a field
% per column; columns of texts (cellstr, string, categorical) are factors. No other toolbox is needed.
%
% Put the folder that holds |+bartmachine| on the path, and compile the MEX file once with |make|, which needs a C++17 compiler, and nothing else. In a
% checkout of the repository the engine's sources are copied first: |python3 bindings/vendor.py matlab/engine|.
%
%   addpath('/path/to/bartMachine/matlab')
%   make
%
% The original article (Kapelner and Bleich 2016) has been cited by about 400 works. Those that used the R package applied it, for instance, to choosing
% between psychotherapies for depression (Cohen et al. 2020), dosing warfarin (Steiner et al. 2021), predicting childhood asthma (Ahmadiankalati et al.
% 2024), gait analysis in children with cerebral palsy (Schwartz et al. 2024), forecasting peak electricity load (Chen et al. 2016), the reliability of
% power grids (Dehghani, Zamanian and Shafieezadeh 2021), energy savings in buildings (Touzani et al. 2019), the recovery of forests after fire (Sun et
% al. 2021), measuring soil carbon (Goodwin et al. 2022), non-response in surveys (Küfner, Sakshaug and Zins 2022), the success of crowdfunding
% campaigns (Blanchard et al. 2023), the effects of contact between ethnic groups (Asimovic, Ditlmann and Samii 2024) and the arrival time of solar
% storms (Chen et al. 2025).
%
% _Changes since the original publication_ summarizes what is new since then. _Overview of BART_ introduces the model, and _How bartMachine works_ its
% speed, its handling of missing data and its method of variable selection. _Fitting and checking a regression model_ fits a model step by step and
% checks its assumptions and convergence, and _Understanding a model_ explores what the model has learned. _Missing data and variable selection_ fits
% data with missing values and selects variables, _Priors and interactions_ shapes the prior and finds interactions, _Extensions of the model_ extends
% the model, and _Saving and reproducing_ saves and reproduces models. _Features for classification_ turns to classification, and _Models built on the
% fits_ to causal effects, survival, competing risks, recurrent events and responses with many zeros. _Calibration and other packages_ introduces other
% BART packages and summarizes a study that compares them, and _Interoperability_ shows how models move between the languages and how AI assistants can
% use the package. We conclude, with our plans, in the _Discussion_.

%% Changes since the original publication
% The original article describes version 1.2.1 of the R package, whose engine was written in Java. This is what has changed since. The toolbox for
% MATLAB came with version 2.3.0 and has all of it; the file |NEWS.md| of the R package has the full record.
%
% * *A new engine.* Since version 2.0 the engine is written in C++, and needs no other software. Since version 2.1.0 all computation is done in the engine, which is why it could be given to other languages. The model is the same: before its random number generator was replaced, the new engine reproduced the trees of the old one exactly, on 32 models that cover all settings. The license is MIT.
% * *Speed.* The engine has been rewritten for speed and memory (see _Speed improvements and parallelization_); in version 2.2.0 a fit takes half to four fifths of the time of version 2.1.0. Every function that builds many models (cross-validation, the permutation tests, variable selection, and the averages over replicates) builds them in parallel.
% * *Corrected tests.* Version 2.1.0 corrected the omnibus test of all covariates for regression and the linearity test, which had rejected always in versions 1.4.2 to 2.0.0, the tests of several covariates, which are now permuted as a unit, the covariate tests for classification, the counts and standard errors of the interactions, and, for data with factors, which predictors the interaction constraints apply to.
% * *Several chains and convergence diagnostics.* The number of chains does not have to equal the number of cores, and chains can start from trees drawn from the prior. The diagnostics report the split $\hat{R}$, the bulk and tail effective sample sizes (Vehtari et al. 2021) and Geweke's (1992) $z$-scores, and the summary of a model shows its $\hat{R}$ (see _Multiple chains_).
% * *Building in the background.* A build can return at once while the chains run; the model can be followed, stopped early and then used (see _Building in the background_). New in version 2.4.0.
% * *Reproducibility.* A seed makes a model reproducible on any number of cores and every platform, and also everything that is computed with it, such as the folds of cross-validation and the permutations of the tests (see _Reproducibility_).
% * *Interaction constraints* restrict which predictors may interact, along the whole path from the root of a tree to a leaf (see _Interaction constraints_).
% * *New priors and starts.* Since version 2.2.0 the sparse prior learns which predictors to split on (see _Informed prior information on covariates_), and $k$ can be drawn along with the trees (see _Model building_); since version 2.3.0 both are defaults, the latter for classification with two classes only. Off by default: chains that start from good trees, and splits that separate sets of levels of a factor. Turn both off for the models of version 2.2.0.
% * *Cross-validation.* The hyperparameters can be searched over ranges instead of trying every point of a grid, and covariate tests can stop early. For classification, they are chosen by the out-of-fold Brier score by default, with a new default grid for $k$. The tree prior's $\alpha$ can be cross-validated too. Since version 2.4.0 a drawn $k$ can be compared with fixed ones, models with the sparse prior with models without it, and a constant with a varying noise variance, and a regression can be judged by the log predictive density.
% * *Sampler options.* Chains can be thinned (see _Multiple chains_), and split values can be drawn from an evenly spaced grid (see _Split values from a grid_). The change proposal can alter any split of a tree (see _Sampling to Modify Tree Structure_).
% * *Saving models.* Since version 2.3.0 a model is saved to a file, a fraction of the former size, that every language reads (see _Model persistence across sessions and languages_).
% * *Tree proposals.* Version 1.4.5 corrected the Metropolis-Hastings ratios of the grow and prune steps and the tree prior: the grow step's leaf count is now the number of terminal nodes it can split, the probability of proposing a grow at a single root node is 1, and a terminal node that cannot be split has prior split probability zero. On a small problem whose posterior over trees can be enumerated, the total variation distance between the sampler's draws and the posterior fell from 0.18 to 0.004, and in an exact simulation-based calibration the share of extreme ranks of $f(\mathbf{x})$ moved from 0.193 to 0.199 (0.200 expected), removing a small excess spread of the posterior draws.
% * *New models (2.3.0; in this package with 2.4.0 at the latest).* More than two classes; models built on the fits for causal effects, survival, competing risks, recurrent events and responses with many zeros; a linear part and random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian causal forests, quantiles, errors of any shape and counts.
% * *Other languages (2.3.0).* Packages for thirteen languages besides R on the same engine, which read and write the same model file (see _Other languages_).
% * *Checks of the predictions (2.4.0).* Calibration, simulated against observed responses, regions of systematic error and extrapolation (see _Checking the predictions_), the assumptions behind a causal effect (see _Causal effects_) and survival predictions (see _Survival times_).
% * *Priors (2.4.0).* The standard deviation of random intercepts has a half-Cauchy prior, which changes the results of all models with them (see _A linear part and random intercepts_). |'VariancePriorSd'| sets how much the noise of a heteroskedastic model may vary a priori. The model of a causal effect can keep the treatment out of the sparse prior (|'SparseCovariatesOnly'|, see _Causal effects_).
% * *Sampling error (2.4.0).* The summary of a model shows how far the mean prediction is still off because the draws are finite, if there are two chains or more (see _Model building_).
% * *Exact prediction intervals.* Since version 2.2.0 they are the quantiles of the posterior predictive distribution instead of those of a simulation from it (see _Credible intervals and prediction intervals_).

% BEGIN THEORY overview (made by doc/make_vignette.py from bindings/vignette/theory.md: do not edit)
%% Overview of BART
% BART is a Bayesian approach to nonparametric function estimation using regression trees. Regression trees rely on recursive binary
% partitioning of predictor space into a set of hyperrectangles in order to approximate some unknown function $f$. The predictor space has
% dimension equal to the number of variables, which we denote $p$. Tree-based regression models have an ability to flexibly fit interactions
% and nonlinearities. Models composed of sums of regression trees have an even greater ability than single trees to capture interactions and
% non-linearities as well as additive effects in $f$.
%
% BART can be considered a sum-of-trees ensemble, with a novel estimation approach relying on a fully Bayesian probability model.
% Specifically, the BART model can be expressed as:
%
% $$\begin{array}{rcl} \mathbf{Y}= f(\mathbf{X}) + \mathbf{\mathcal{E}}\approx \mathcal{T}_{1}^{\mathcal{M}}(\mathbf{X}) + \mathcal{T}_{2}^{\mathcal{M}}(\mathbf{X}) + \ldots + \mathcal{T}_{m}^{\mathcal{M}}(\mathbf{X}) + \mathbf{\mathcal{E}}, \quad\quad \mathbf{\mathcal{E}}\sim \mathcal{N}_{n}\left(\mathbf{0},\,\sigma^2\mathbf{I}_n\right), \end{array} \qquad (1)$$
%
% where $\mathbf{Y}$ is the $n \times 1$ vector of responses, $\mathbf{X}$ is the $n \times p$ design matrix (the predictors column-joined)
% and $\mathbf{\mathcal{E}}$ is the $n \times 1$ vector of noise. Here we have $m$ distinct regression trees, each composed of a tree
% structure, denoted by $\mathcal{T}_{}$, and the parameters at the terminal nodes (also called leaves), denoted by $\mathcal{M}$. The two
% together, denoted as $\mathcal{T}_{}^{\mathcal{M}}$ represents an entire tree with both its structure and set of leaf parameters.
%
% The structure of a given tree $\mathcal{T}_{t}$ includes information on how any observation recurses down the tree. For each nonterminal
% (internal) node of the tree, there is a "splitting rule" taking the form $\mathbf{x}_j < c$, which consists of the "splitting variable"
% $\mathbf{x}_j$ and the "splitting value" $c$. An observation moves to the left child node if the condition set by the splitting rule is
% satisfied (and it moves to the right child node otherwise). The process continues until a terminal node is reached. Then, the observation
% receives the leaf value of the terminal node. We denote the set of the tree's leaf parameters as $\mathcal{M}_t = \{\mu_{t,1}, \mu_{t,2},
% \ldots, \mu_{t_{b_t}}\}$ where $b_t$ is the number of terminal nodes for a given tree. The observation's predicted value is then the sum of
% the $m$ leaf values arrived at by recursing down all $m$ trees.
%
% BART can be distinguished from other ensemble-of-trees models due to its underlying probability model. As a Bayesian model, BART consists of
% a set of priors for the structure and the leaf parameters and a likelihood for data in the terminal nodes. The aim of the priors is to
% provide regularization, preventing any single regression tree from dominating the total fit.
%
% We provide an overview of the BART priors and likelihood and then discuss how draws from the posterior distribution are made. A more
% complete exposition can be found in Chipman, George, and McCulloch (2010).

%% Priors and Likelihood
% The prior for the BART model has three components: (1) the tree structure itself, (2) the leaf parameters given the tree structure, and (3)
% the error variance $\sigma^2$ which is independent of the tree structure and leaf parameters
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{1}^{\mathcal{M}},\ldots,\mathcal{T}_{m}^{\mathcal{M}}, \sigma^2\right) &=& \left[\prod_{t}\mathrm{P}\left(\mathcal{T}_{t}^{\mathcal{M}}\right)\right]\mathrm{P}\left(\sigma^2\right) = \left[\prod_{t}\mathrm{P}\left(\mathcal{M}_t~|~\mathcal{T}_{t}\right)\mathrm{P}\left(\mathcal{T}_{t}\right)\right]\mathrm{P}\left(\sigma^2\right)  \\ &=& \left[\prod_{t}\prod_{\ell}\mathrm{P}\left( \mu_{t,\ell}~|~\mathcal{T}_{t}\right)\mathrm{P}\left(\mathcal{T}_{t}\right)\right]\mathrm{P}\left(\sigma^2\right), \end{array}$$
%
% where the last equality follows from an additional assumption of conditional independence of the leaf parameters given the tree's structure.
%
% We first describe $\mathrm{P}\left(\mathcal{T}_{t}\right)$, the component of the prior which affects the locations of nodes within the tree.
% Node depth is defined as distance from the root. Thus, the root itself has depth 0, its first child node has depth 1, etc. Nodes at depth
% $d$ are nonterminal with prior probability $\alpha(1+d)^{-\beta}$ where $\alpha \in (0,1)$ and $\beta \in [0, \infty]$. This component of
% the tree structure prior has the ability to enforce shallow tree structures, thereby limiting complexity of any single tree and resulting in
% more model regularization. Default values for these hyperparameters of $\alpha = 0.95$ and $\beta = 2$ are recommended by Chipman, George,
% and McCulloch (2010).
%
% For nonterminal nodes, splitting rules occur in two parts. First, the predictor is randomly selected to serve as the splitting variable. In
% the original formulation, each available predictor is equally likely to be chosen from a discrete uniform distribution with probability that
% each variable is selected with probability $1/p$. This is relaxed in our implementation to allow for a generalized Bernoulli distribution
% where the user specifies $p_1, p_2, \ldots, p_p$ (such that $\sum_{j=1}^p p_j = 1$), where each denotes the probability of the $j$th
% variable being selected a priori. See Section _Informed Prior Information on Covariates_ on the covariate prior feature for further details;
% since version 2.3.0 these probabilities are by default themselves drawn from the sparse Dirichlet prior of Linero (2018), with these values
% as its mean. Additionally, note that "structural zeroes," variables that do not have any valid split values, are assigned probability zero
% in the implementation (see Appendix _Grow Proposal_ for details). Once the splitting variable is chosen, the splitting value is chosen from
% the multiset (the non-unique set) of available values at the node via the discrete uniform distribution.
%
% We now describe the prior component $\mathrm{P}\left(\mathcal{M}_t~|~\mathcal{T}_{t}\right)$ which controls the leaf parameters. Given a
% tree with a set of terminal nodes, each terminal node (or leaf) has a continuous parameter (the leaf parameter) representing the "best
% guess" of the response in this partition of predictor space. This parameter is the fitted value assigned to any observation that lands in
% that node. The prior on each of the leaf parameters is given as: $\mu_\ell ~{\buildrel \mbox{iid} \over \sim}~\mathcal{N}\left(\mu_\mu /
% m,\,\sigma^2_\mu\right)$. The expectation, $\mu_\mu$, is picked to be the range center, $(y_{\mbox{min}} + y_{\mbox{max}}) / 2$. The range
% center can be affected by outliers. If this is a concern, the user can log-transform or windsorize the response before model construction.
%
% The variance hyperparameter $\sigma^2_\mu$ is empirically chosen so that the range center plus or minus $k = 2$ variances cover 95% of the
% provided response values in the training set (where $k=2$ corresponding to 95% coverage is only by default and can be customized). Thus,
% since there are $m$ trees, we then choose $\sigma_\mu$ such that $m \mu_\mu - k\sqrt{m} \sigma_\mu = y_{\mbox{min}}$ and $m \mu_\mu +
% k\sqrt{m} \sigma_\mu = y_{\mbox{max}}$. The aim of this prior is to provide model regularization by shrinking the leaf parameters towards
% the center of the distribution of the response. The larger the value of $k$, the smaller the value of $\sigma^2_\mu$, resulting in more
% model regularization.
%
% The final prior is on the error variance and is chosen to be $\sigma^2\sim \mbox{InvGamma}\left(\nu / 2,\,\nu\lambda / 2\right)$. $\lambda$
% is determined from the data so that there is a $q = 90\%$ a priori chance (by default) that the BART model will improve upon the RMSE from
% an ordinary least squares regression. Therefore, the majority of the prior probability mass lies below the RMSE from least squares
% regression. Additionally, this prior limits the probability mass placed on small values of $\sigma^2$ to prevent overfitting. Thus, the
% higher the value of $q$, the larger the values of the sampled $\sigma^2$'s, resulting in more model regularization.
%
% Note that the adjustable hyperparameters are $\alpha$, $\beta$, $k$, $\nu$ and $q$. Additionally, $m$, the number of trees, must be chosen.
% Default values generally provide good performance, but optimal tuning can be achieved automatically via cross-validation, a feature
% implemented and described in Section _Model Building_.
%
% Along with a set of priors, BART specifies the likelihood of responses in the terminal nodes. They are assumed a priori normal with the mean
% being the "best guess" in the leaf at the moment (i.e., in the current MCMC iteration) and variance being the best guess of the variance at
% the moment, $y_\ell \sim \mathcal{N}\left(\mu_\ell,\,\sigma^2\right)$.

%% Posterior Distribution and Prediction
% A Metropolis-within-Gibbs sampler (Geman and Geman 1984; Hastings 1970) is employed to generate draws from the posterior distribution of
% $\mathrm{P}(\mathcal{T}_{1}^{\mathcal{M}}, \ldots, \mathcal{T}_{m}^{\mathcal{M}}, \sigma^2~|~\mathbf{y})$. A key feature of this sampler for
% BART is to employ a form of "Bayesian backfitting" (Hastie and Tibshirani 2000) where the $j$th tree is fit iteratively, holding all other
% $m-1$ trees constant by exposing only the residual response that remains unfitted:
%
% $$\begin{array}{rcl} \mathbf{R}_{-j} := \mathbf{y}- \sum_{t \neq j} \mathcal{T}_{t}^{\mathcal{M}}(\mathbf{X}). \end{array} \qquad (2)$$
%
% The sampler,
%
% $$\begin{array}{rcl} 1: && \mathcal{T}_{1} ~|~ \mathbf{R}_{-1}, \sigma^2\\ \nonumber 2: && \mathcal{M}_1 ~|~ \mathcal{T}_{1}, \mathbf{R}_{-1}, \sigma^2\\ \nonumber 3: && \mathcal{T}_{2} ~|~ \mathbf{R}_{-2}, \sigma^2\\ \nonumber 4: && \mathcal{M}_2 ~|~ \mathcal{T}_{2}, \mathbf{R}_{-2}, \sigma^2\\  \nonumber \vdots &&  \\\nonumber 2m -1: && \mathcal{T}_{m} ~|~ \mathbf{R}_{-m}, \sigma^2\\\nonumber 2m: && \mathcal{M}_m ~|~ \mathcal{T}_{m}, \mathbf{R}_{-m}, \sigma^2\\ \nonumber 2m + 1: && ~\,\sigma^2~|~ \mathcal{T}_{1}, \mathcal{M}_1, \ldots, \mathcal{T}_{m}, \mathcal{M}_m, \mathbf{\mathcal{E}}, \nonumber \end{array} \qquad (3)$$
%
% proceeds by first proposing a change to the first tree's structure $\mathcal{T}_{}$ which is accepted or rejected via a Metropolis-Hastings
% step. Note that sampling from the posterior of the tree structure does not depend on the leaf parameters, as they can be analytically
% integrated out of the computation (see Appendix  _Grow Proposal_). Given the tree structure, samples from the posterior of the $b$ leaf
% parameters $\mathcal{M}_1 := \left\{\mu_1, \ldots, \mu_b\right\}$ are then drawn. This procedure progresses iteratively for each tree, using
% the updated set of partial residuals $\mathbf{R}_{-j}$. Finally, conditional on the updated set of tree structures and leaf parameters, a
% draw from the posterior of $\sigma^2$ is made based on the full model residuals $\mathbf{\mathcal{E}}:= \mathbf{y}- \sum_{t = 1}^m
% \mathcal{T}_{t}^{\mathcal{M}}(\mathbf{X})$.
%
% Within a given terminal node, since both the prior and likelihood are normally distributed, the posterior of each of the leaf parameters in
% $\mathcal{M}$ is conjugate normal with its mean being a weighted combination of the likelihood and prior parameters (lines $2,~4, \ldots,
% 2m$ in Equation set (3)). Due to the normal-inverse-gamma conjugacy, the posterior of $\sigma^2$ is inverse gamma as well (line $2m+1$ in
% Equation set (3)). The complete expressions for these posteriors can be found in Gelman et al. (2004).
%
% Lines $1,~3,\ldots,~2m-1$ in Equation set (3) rely on Metropolis-Hastings draws from the posterior of the tree distributions. These involve
% introducing small perturbations to the tree structure: growing a terminal node by adding two child nodes, pruning two child nodes (rendering
% their parent node terminal), or changing a split rule. We denote the three possible tree alterations as: GROW, PRUNE, and CHANGE.[^1] The
% mathematics associated with the Metropolis-Hastings step are tedious. Appendix _Sampling to Modify Tree Structure_ contains the explicit
% calculations. Once again, over many MCMC iterations, trees evolve to capture the fit left currently unexplained.
%
% Pratola et al. (2013) argue that a CHANGE step is unnecessary for sufficient mixing of the Gibbs sampler. While we too observed this to be
% true for estimates of the posterior means, we found that omitting CHANGE can negatively impact the variable inclusion proportions (the
% feature introduced in Section _Variable Importance_). As a result, we implement a modified CHANGE step where we only propose new splits for
% nodes that are singly internal. These are nodes where both children nodes are terminal nodes (details are given in Appendix _Change
% Proposal_). After a singly internal node is selected we (1) select a new split attribute from the set of available predictors and (2) select
% a new split value from the multiset of available values (these two uniform splitting rules were explained in detail previously). We
% emphasize that the CHANGE step does not alter the tree structure.
%
% All $2m+1$ steps represent a _single_ Gibbs iteration. We have observed that generally no more than 1,000 iterations are needed as "burn-in"
% (the default package setting is 250). See Section _Assumption Checking_ for the use of convergence diagnostics. An additional 1,000
% iterations are usually sufficient to serve as draws from the posterior for $f(\mathbf{x})$. A single predicted value $\hat{f}(\mathbf{x})$
% can be obtained by taking the average of the posterior values and a quantile estimate can be obtained by computing the appropriate quantile
% of the posterior values. Additional features of the posterior distribution will be discussed in Section _Fitting and Checking a Regression
% Model_.

%% BART for Classification
% BART can easily be modified to handle classification problems for categorical response variables. In Chipman, George, and McCulloch (2010),
% only binary outcomes were explored but recent work has extended BART to the multiclass problem (Kindo, Wang, and Peña 2016). Since version
% 2.3.0 our implementation handles more than two classes as well (Section _More than Two Classes_); this section describes the binary case.
%
% For the binary classification problem (coded with outcomes "0" and "1"), we assume a probit model,
%
% $$\begin{array}{rcl} \mathrm{P}\left(Y = 1~|~\mathbf{X}\right) = \Phi\left(\mathcal{T}_{1}^{\mathcal{M}}(\mathbf{X}) + \mathcal{T}_{2}^{\mathcal{M}}(\mathbf{X}) + \ldots + \mathcal{T}_{m}^{\mathcal{M}}(\mathbf{X})\right), \end{array}$$
%
% where $\Phi$ denotes the cumulative density function of the standard normal distribution. In this formulation, the sum-of-trees model serves
% as an estimate of the conditional probit at $\mathbf{x}$ which can be easily transformed into a conditional probability estimate of $Y=1$.
%
% In the classification setting, the prior on $\sigma^2$ is not needed as the model assumes $\sigma^2=1$. The prior on the tree structure
% remains the same as in the regression setting and a few minor modifications are required for the prior on the leaf parameters.
%
% Sampling from the posterior distribution is again obtained via Gibbs sampling in combination with a Metropolis-Hastings step outlined in
% Section _Posterior Distribution and Prediction_. Following the data augmentation approach of Albert and Chib (1993), an additional vector of
% latent variables $\mathbf{Z}$ is introduced into the Gibbs sampler. Then, a new step is created in the Gibbs sampler where draws of
% $\mathbf{Z}\,|\,\mathbf{y}$ are obtained by conditioning on the sum-of-trees model:
%
% $$\begin{array}{rcl} Z_i~|~y_i=1 &\sim& \mbox{max}\left\{N\left(\sum_t \mathcal{T}_{t}^{\mathcal{M}}\left(\mathbf{X}\right),1\right), \,0\right\} ~~\mbox{and}~~\\ Z_i~|~y_i = 0  &\sim& \mbox{min}\left\{N\left(\sum_t \mathcal{T}_{t}^{\mathcal{M}}\left(\mathbf{X}\right),1\right), \,0\right\}. \end{array}$$
%
% Next, $\mathbf{Z}$ is used as the response vector instead of $\mathbf{y}$ in all steps of Equation (3).
%
% Upon obtaining a sufficient number of samples from the posterior, inferences can be made using the posterior distribution of conditional
% probabilities and classification can be undertaken by applying a threshold to the averages (or another summary) of these posterior
% probabilities. The relevant classification features of _bartMachine_ are discussed in Section _sec:classification_features_.
% END THEORY overview

%% How bartMachine works
% The package divides its work among threads at the level of the chains, the predictions and the models of the functions that build many. A model holds
% the entire posterior distribution of the tree ensembles, so predictions and everything else about the trees need no new run of the Gibbs sampler, and
% it can be saved (see _Model persistence across sessions and languages_). _Calibration and other packages_ reports its predictive accuracy on many data
% sets.

%% Speed improvements and parallelization
% The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
% functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
% options decide this:
%
% * |'NumChains'|, an option of the model, the number of chains. Each runs its own burn-in of |'NumBurnIn'| iterations and then draws |NumSamples / NumChains| (rounded up) posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is a chain per core unless |num_chains| is set.
% * |'NumThreads'|, the number of threads of the engine, an option of every call that computes (by default the number of processors). It does not change any result: with a |'Seed'| and |'NumChains'|, a model is the same for every number of threads and on every machine.
%
% A machine that runs several programs with bartMachine at once should give each of them a thread or two.
%
% With the default 250 burn-in iterations, 1,000 posterior samples and four chains, each chain draws 500 samples: 250 for its burn-in and 250 that are
% kept. This has the drawback that the burn-in is repeated in every chain (which suffers from Amdahl's law), but the chains are independent, so their
% pooled samples are less correlated, which may predict better. Prediction and the other features scale with the number of cores without such
% diminishing returns.
%
% The threads are provided by OpenMP (Dagum and Menon 1998), the standard interface for shared-memory parallelism in C++. Work is split into independent
% units: a Gibbs chain when models are built, and a block of records for predictions and intervals. Each thread takes the next unit as soon as it has
% finished one, so the cores stay busy even if some units take longer than others. A function that builds many models puts the chains of all of them in
% one such queue. All threads read the same copy of the training data, and each chain has its own random number generator, so the results do not depend
% on which thread does what. The threads work in slices of about 0.1 seconds, between which the engine checks whether the user has asked to stop. If the
% engine was compiled without OpenMP, everything runs on one core with the same results.
%
% A number of computational shortcuts make the sampler fast:
%
% * The unfitted responses of each tree (Equation (4) of _Overview of BART_) need not be computed from all trees: a running vector is updated as the Gibbs sampler goes from tree to tree, and the residuals for the draw of $\sigma^2$ come from it too.
% * The likelihood ratios are functions of the squared sums of the responses only, and do not need the sum of the squares (see _Sampling to Modify Tree Structure_).
% * A tree proposal is made on the tree itself and undone if rejected, instead of on a copy. Candidate split values are found from ranks computed once per model. The running vectors are updated for one tree and prepared for the next in a single pass over the data, for which each tree stores the leaf of every observation in two bytes.
% * The inner loops use the vector instructions of the processor, chosen when the program runs, in a way that gives the same results on every processor. The engine has its own exponential and logarithm, so that a model with a given seed has the same numbers on every platform.
% * The roots of all trees share one list of the records. Folds of cross-validation and permuted predictors derive their ranks from those of the data instead of sorting again, and a permutation copies only the columns it permutes. Whether a proposed leaf could be split further is settled by a few of its records instead of their list, which makes fits for data with ties (integers, rounded values and the dummies of factors) about twice as fast.
% * Prediction passes blocks of 64 records down a tree at a time. Most trees keep their splits from one posterior sample to the next; their records are not routed again, and for the posterior mean of a regression model such a run of trees is replaced by one tree with averaged leaf values, so that the predictions take a third of the time or less.
%
% With these, a fit of version 2.2.0 takes 0.58 to 0.79 of the time of version 2.1.0 on one core, and 0.12 to 0.47 for data with ties. R keeps the data
% of a prediction in memory for the next call, which its option |keep_in_memory| controls; here nothing of the data is kept between predictions, so
% there is no such option.
%
% The in-sample statistics of a model are its predictions of the training data $\hat{y}$, the residuals $e = y - \hat{y}$, the $L_1$ error $\sum |e_i|$,
% the $L_2$ error $\sum e_i^2$, the pseudo-$R^2$, which is $1 - L_2 / \sum (y_i - \bar{y})^2$, and the root mean squared error $\sqrt{L_2 / n}$.
%
% <https://raw.githubusercontent.com/kapelner/bartMachine/master/R/vignettes/speed_full4.png One figure> shows, and
% <https://raw.githubusercontent.com/kapelner/bartMachine/master/R/vignettes/speed_zoomed4.png another> for small samples, the time to build a model by
% the number of records $n$, for a linear regression with 20 normal covariates and $m = 50$ trees. The timings are those of the original article, for
% version 1.2.1 in Java on a computer with four cores, and are kept for the record; current versions are considerably faster. The engine no longer needs
% the options of that version that they compare (|mem_cache_for_speed| and |run_in_sample|).
%
% The time is approximately linear in $n$, and largely unaffected by the number of predictors (Chipman, George and McCulloch 2010). In version 1.2.1
% four cores instead of one saved about 30% of it, and leaving out the in-sample statistics about half.

%% Missing data in bartMachine
% The engine incorporates missing data natively into both model building and prediction (Kapelner and Bleich 2015). Of the ways to do so in tree-based
% methods (reviewed by Ding and Simonoff 2010) it uses "Missing Incorporated in Attributes" (MIA; Twala, Jones and Hand 2008), which extends the
% splitting rules to (a) also send the missing values to the left or to the right and (b) use missingness itself as a variable to split on. For a
% predictor $j$ and a split value $x^*_{ij}$ the rules are:
%
% * If $x_{ij}$ is missing, send it to the left; if it is present and $x_{ij} \le x^*_{ij}$, send it to the left, otherwise to the right.
% * If $x_{ij}$ is missing, send it to the right; if it is present and $x_{ij} \le x^*_{ij}$, send it to the left, otherwise to the right.
% * If $x_{ij}$ is missing, send it to the left; if it is present, send it to the right.
%
% These rules are drawn uniformly during the grow and change steps. To split on missingness itself, dummy vectors of length $n$ are made for the $p$
% attributes, $M_1, \ldots, M_p$, which are 1 where the entry is missing and 0 where it is present. The training matrix is augmented with them, which
% can increase the number of predictors by up to a factor of 2; but BART's run time increases only negligibly in the number of covariates (Chipman,
% George and McCulloch 2010, Section 6), which has been our experience with the augmented matrix too. _Incorporating missing data_ below builds such a
% model.

%% Variable selection by permutation
% The variable selection of Bleich et al. (2014) suits problems where few of many covariates influence the response. It uses the _variable inclusion
% proportions_: the proportion of times each predictor is chosen for a splitting rule among all splitting rules of the model (see _Variable
% importance_). First the model's proportions are computed. Then the response is permuted, which breaks its relationship with the covariates, and the
% model is built again; its proportions are "null" ones. Repeated many times, this gives a null distribution. Three rules, in the order of their
% stringency, select from it:
%
% * *Local*: select a predictor if its proportion exceeds the $1 - \alpha$ quantile of its own null distribution, the observed proportion counted as one of its values.
% * *Global SE*: select it if its proportion exceeds a threshold from the mean and the standard deviation of its own null distribution with a multiplier shared by all predictors. (Since version 2.2.0 the multiplier comes from null proportions that are standardized as the observed ones are, by all other values, so that this rule too selects any useless predictor with probability at most $\alpha$.)
% * *Global Max*: select it if its proportion exceeds the $1 - \alpha$ quantile of the maximum of the null proportions over all predictors, the observed proportion again counted as one of its values.
%
% With $B$ permutations, the local and the global max rule select a proportion if at most $\alpha(B + 1) - 1$ of the null values are at least as large,
% e.g., 4 of 100 for $\alpha = 0.05$. At least $1/\alpha - 1$ permutations are therefore needed to select anything, 19 for $\alpha = 0.05$. Bleich et
% al. (2014) and versions before 2.1.0 use the quantile of the null values alone, which can select a useless predictor slightly more often than $\alpha$
% (Phipson and Smyth 2010).
%
% The global SE rule is a compromise, but behaves more similarly to the global max rule. The best rule depends on how sparse the problem is, which is
% often unknown, so cross-validation can choose it. That performs favorably compared to variable selection by the "importance scores" of random forests,
% which rely on the loss of out-of-bag accuracy when the values of a predictor are shuffled (Bleich et al. 2014). _Selecting variables_ below shows all
% of this.

%% Fitting and checking a regression model
% We illustrate the toolbox with real and simulated data, first for regression.

%% Computing parameters
% R's vignette sets four cores with |set_bart_machine_num_cores(4)|, so that its models have four chains. To get its numbers, every model here sets
% |'NumChains', 4| where R leaves it to the number of cores, and the seeds that R gives; the models that R's functions build with one chain (the models
% of the folds of cross-validation for regression, and the models of permuted responses for variable selection) get |'NumChains', 1|. The models whose
% summary is printed, and those whose predictions are checked with models of folds, instead have a chain per thread on four threads (|'NumThreads', 4|),
% which is the same model, as R's summary mentions the chains only when they were set, and the models of the folds have one chain only when they were
% not.
%
% Ctrl+C stops every long call, and a |'Progress'| function can report on it, or stop it by returning false. A model is a handle object; its trees are
% kept by the engine and freed by |delete(model)| or when the model is cleared.
%
% The data of R's vignette are in the repository as CSV files (|bindings/vignette/data|, written by |export_data.R| with 17 significant digits, so that
% every language reads the same numbers); those that R simulates were drawn there with R's random numbers, which no other language has. |readCsv| reads
% them into a struct with a field per column: a column whose values are all numbers is numeric, with NaN for an empty field; the others are cellstr
% columns, factors for the toolbox, with '' for an empty field.
%
% The following sections use a dataset of $n = 201$ automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
% Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
% original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
% price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's |na.omit()| does, and separate the predictors
% from the response:

DATA = fullfile('..', '..', 'bindings', 'vignette', 'data');   % from matlab/doc
global VIGNETTE_NUMBERS
VIGNETTE_NUMBERS = struct();   % the numbers that check_vignette.py compares with R's: check(line of R's block, name, values)

%%

automobile = completeRows(readCsv(fullfile(DATA, 'automobile.csv')));
[X, y] = withoutField(automobile, 'log_price');
fprintf('toolbox %s, engine %s; %d cars, %d columns\n', bartmachine.version(), bartmachine.engineVersion(), numel(y), numel(fieldnames(X)));

%%
% After leaving out rows, a factor may lose levels: R drops them, and the toolbox takes the levels of a factor from its values, so that the model has 41
% features, as in R.

%% Model building
% The default hyperparameters follow Chipman, George and McCulloch (2010): $m = 50$ trees, $\alpha = 0.95$, $\beta = 2$, $k = 2$, $q = 0.9$, $\nu = 3$,
% and GROW / PRUNE / CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally
% important _a priori_. |bartmachine.defaultOptions()| lists them all. A default model:

bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumThreads', 4);

%%
% The model is for regression because the response is numeric. |disp(model)| (or typing its name) shows R's summary of a model (what R prints for
% |bart_machine|), line for line, from the engine, and |summary(model)| returns it as text; |showSummary| prints it:

showSummary(bart_machine, 638);

%%
% Line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to build
% the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of $\sigma^2$ is based,
% line 7 the model's estimate of $\sigma^2$, the average of its draws, and line 8 the largest split $\hat{R}$ of $f(x)$ at 50 training rows across the
% four chains: values above 1.01 suggest that the chains have not converged to the same distribution (see _Multiple chains_ below). Then come in-sample
% statistics and tests of the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for
% caution with what relies on the normality of the noise, such as prediction intervals.
%
% Out-of-sample statistics show how much a model overfits. |bartmachine.kFoldCv| gives the out-of-fold predictions of $k$-fold cross-validation, for
% every point of a grid of hyperparameters (here one point, the defaults); R's |k_fold_cv| adds the errors, which |errorsOf| computes as R does. The
% folds are drawn from the seed, as in R. For regression, the models of the folds have one chain each, as in R:

cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 1);
oos = errorsOf(y, cv.Predictions(:, 1));
fprintf('%.6f ', cv.Predictions(1:7, 1)); fprintf('...\n');
fprintf('L1_err %.7g, L2_err %.7g, rmse %.7g, PseudoRsq %.7g\n', oos.L1_err, oos.L2_err, oos.rmse, oos.PseudoRsq);
check(694, 'y_hat', cv.Predictions(:, 1)); check(694, 'L1_err', oos.L1_err); check(694, 'L2_err', oos.L2_err);
check(694, 'rmse', oos.rmse); check(694, 'PseudoRsq', oos.PseudoRsq);

%%
% The pseudo-$R^2$ is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller). Folds can
% also be given, as |'FoldsVec'| (the fold of every row).
%
% How does the number of trees $m$ change the out-of-sample error? R's vignette answers with |rmse_by_num_trees| over 12 numbers of trees from 5 to
% 5,000 and 200 random splits of the data, which takes about an hour on ten cores. |bartmachine.rmseByNumTrees| is the same function; this page runs it
% with its defaults (up to 200 trees, 4 replicates), with R's settings for these models:

rmses = bartmachine.rmseByNumTrees(X, y, [], 'Seed', 1, 'NumChains', 4);
bartmachine.plot(rmses);

%%
% The error falls quickly up to about $m = 50$ and only slowly after that: in R's figure, with 5,000 trees the RMSE is about 3% lower than with 50, at
% roughly a hundred times the computing time. That is why 50 is the default.
%
% Other hyperparameters may help too. R's |bartMachineCV| builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
% default $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$. |bartmachine.kFoldCv| takes the points of
% the grid, as a struct array, which pairs $\nu$ with $q$; the rest is a few lines (|cvModel|, which fits the winner with |bartmachine.bartMachine|).
% The grid has R's order, in which $m$ changes fastest, as ties go to the first point; the models of the folds have one chain, the final model four.
% Points that differ only in $(\nu, q)$ share the models of their folds, whose draws are reweighted by the ratio of the priors of $\sigma^2$, as in R:

[bart_machine_cv, best, cvStats] = cvModel(X, y);
fprintf('the winner: k = %g, nu = %g, q = %g, m = %d\n', best.K, best.Nu, best.Q, best.NumTrees);
check(780, 'k', best.K); check(780, 'nu', best.Nu); check(780, 'q', best.Q); check(780, 'num_trees', best.NumTrees);

%%
% The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
% with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):

cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 1, 'K', 2, 'Nu', 3, 'Q', 0.99, 'NumTrees', 200);
oos = errorsOf(y, cv.Predictions(:, 1));
fprintf('L1_err %.7g, L2_err %.7g, rmse %.7g, PseudoRsq %.7g\n', oos.L1_err, oos.L2_err, oos.rmse, oos.PseudoRsq);
check(804, 'L1_err', oos.L1_err); check(804, 'L2_err', oos.L2_err); check(804, 'rmse', oos.rmse); check(804, 'PseudoRsq', oos.PseudoRsq);

%%
% The hyperparameter $\alpha$ of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5,
% which favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of $\alpha$ (the columns of |cvStats| are $k$,
% $\nu$, $q$, $m$, $\alpha$ and the RMSE) shows that the default wins:

[~, ~, cvStatsAlpha] = cvModel(X, y, [0.5 0.95]);
minima = [min(cvStatsAlpha(cvStatsAlpha(:, 5) == 0.5, 6)), min(cvStatsAlpha(cvStatsAlpha(:, 5) == 0.95, 6))];
fprintf('alpha 0.5: %.7f   alpha 0.95: %.7f\n', minima);
check(819, 'min_oos_error', minima);

%%
% R's |bartMachineCV| can also search the ranges of the values instead of trying every point (|search = "random"|, |"halving"| or |"bayesopt"|), and
% |sample_k = TRUE| draws $k$ along with the trees, so that one model averages over it. The toolbox has the option |'SampleK'| of
% |bartmachine.bartMachine| (by default on for classification only), and |bartmachine.bartMachineCV| has the searches.
%
% Predictions are made with |predict|. For the first seven automobiles:

yHat = predict(bart_machine_cv, rowsOf(X, 1:7));
fprintf('%.6f ', yHat); fprintf('\n');
check(890, 'y_hat', yHat);

%%
% The line of the summary after the $\hat{R}$ of $f(\mathbf{x})$ is the sampling error of the mean prediction: how far, on average over the same 50
% rows, the posterior means are from those of infinitely many such chains, as a squared difference and a share of the variance of $y$. It is estimated
% from the variance between the chains, and falls as chains or draws are added. It is not a sign of convergence, as it does not see what is left of the
% burn-in.
%
% We recommend 50 trees as a starting point rather than the 200 of Chipman, George and McCulloch (2010): the performance is often similar, and time and
% memory are much less. Large values of $m$ do no harm, as the prior shrinks each tree more when there are more of them, but they bring little. For two
% classes $k$ is drawn with the trees by default, and for every model the probabilities with which the predictors are chosen for splits are learned from
% the data (see _Informed prior information on covariates_). A model that takes long can be built in the background (see _Building in the background_).
%
% *Cross-validation with less work.* With |'CvChainShare'| of 1/3, the models that only compare settings have chains of a third of the length, and
% only the chosen model gets full chains. |'ShareModels'|, when turned off, builds a model for every setting, also for those that differ only in
% $(\nu, q)$. They are also built where too few of the reweighted draws would count.
%
% *Searches.* A grid grows quickly with the number of hyperparameters. |'Search'| searches the ranges of the values given instead, with a fixed amount
% of work: a random search draws settings at random (Bergstra and Bengio 2012), successive halving starts many settings with short chains and keeps the
% best third twice (Jamieson and Talwalkar 2016), and Bayesian optimization tries next what a Gaussian process fitted to the errors so far expects to
% improve most (Jones, Schonlau and Welch 1998). |'SearchBudget'| is the work in settings, by default the size of the grid. In our experiments the
% searches did not choose better than the grid within its own ranges, where the noise of the cross-validated error is what limits the choice, but they
% did when more was searched.
%
% **Drawing $k$.** With |'SampleK'| the variance $\sigma_\mu^2$ of the leaf values, which $k$ otherwise fixes, has an inverse gamma prior and is drawn
% in every Gibbs iteration (He and Hahn 2023). The prior is conjugate, so given the trees and the values $\mu_1, \ldots, \mu_L$ of all their $L$ leaves
%
% $$\sigma_\mu^2 \sim \mathrm{InvGamma}\left(3,\, \beta_\mu\right), \qquad \sigma_\mu^2 \mid \mu_1, \ldots, \mu_L \sim \mathrm{InvGamma}\left(3 + \frac{L}{2},\, \beta_\mu + \frac{1}{2} \sum_{j=1}^{L} \mu_j^2\right).$$
%
% Large leaf values thus raise $\sigma_\mu^2$, which lowers $k$. Each draw corresponds to a $k$, which is $3 / (\sigma_\mu \sqrt{m})$ for classification
% and $0.5 / (\sigma_\mu \sqrt{m})$ for regression, whose response is scaled to a range of 1. For regression $\beta_\mu$ is the variance of that
% response divided by $2m$. For classification it is $18 / (k^2 m)$ with the $k$ given, so that the prior mean of $\sigma_\mu^2$ is the variance that
% this $k$ sets. For two classes a further step moves $k$ and all leaf values together, as $k$ alone mixes slowly. On real classification data drawing
% $k$ lowered the Brier score about as much as cross-validating $k$ did, in a few percent of the time. For regression it made little difference, so it
% is the default for two classes only.
%
% *More to cross-validate (since version 2.4.0).* |'SampleKCvs'| adds a drawn $k$ to the fixed values, and |'SparseCvs'| compares models with and
% without the sparse prior. Neither is in the default grid: in a study on 31 simulated and real problems (|calibration/cv_grid_study| in the
% repository), adding them, or $k = 7$, lowered the held-out error by at most 0.6% on average, within two standard errors of nothing, for 1.3 to 3.5
% times the work. |predict| and |bartmachine.kFoldCv| can give the median or the mode of the posterior draws instead of their mean
% (|'SummarizePosteriorVia'|; _Transforming the response_).
%
% *The loss.* By default a regression is judged by the out-of-fold RMSE, which sees only the predicted mean. With the log density as |'LossFunction'|
% (since version 2.4.0) it is judged by the whole predictive distribution, by the mean log predictive density of the held-out responses. On 29 simulated
% and real problems (|calibration/cv_log_density|) this chose models whose held-out density was 5% higher on average, with a standard error as large, so
% the RMSE remains the default. Neither loss can see credible intervals for $f(\mathbf{x})$ that are too narrow.
%
% When the responses of new data are known, |bartPredictForTestData| gives the predictions and their errors in one call.

%% Assumption checking
% BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
% Gibbs sampler that has converged. The toolbox has a check for each assumption about the noise, with R's names: |checkAssumptionErrorNormality|,
% |checkAssumptionHomoskedasticity| and |checkAssumptionIndependence|. For the sampler see _Convergence of the sampler_ below. This section takes the
% three in turn on the model of the automobile data. (Whether a linear model would have been enough is a question about the linear model, not an
% assumption of BART: see _Is a linear model enough?_, in _Tests_.)

%% Mean-zero and normal noise
% |checkAssumptionErrorNormality| tests the residuals in two ways: the Shapiro-Wilk test of normality, and the $t$-test of a mean of zero, which is the
% one in the model's summary. Its result has the tests, and it draws the normal QQ-plot of the residuals, as R does (|'Plot', false| leaves it out).

normality = checkAssumptionErrorNormality(bart_machine_cv);
t = normality.Table;
disp(t);
tableRows = @(byColumn) byColumn(~isnan(byColumn))';   % row by row, without the degrees of freedom of the tests that have none
check(921, 'table', tableRows([t.statistic, t.p_value, t.n]'));

%%
% The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
% shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's |qqline| does.
%
% The residuals are not the noise: BART shrinks them, and they depend on each other. In simulations with normal noise the Shapiro-Wilk test nevertheless
% keeps its level, and loses little power against the same test applied to the noise itself, which only a simulation can do (|calibration/normality/| in
% the repository). The $t$-test says nothing about the noise: the residuals of a BART model average almost exactly zero by construction, and it did not
% reject once in these 1,400 data sets. The table has the percentage of data sets in which the Shapiro-Wilk test rejected at the 5% level:
%
%   Noise                   Residuals, n = 200  Residuals, n = 500  The noise itself, n =  The noise itself, n =
%                                                                   200                    500
%   ------------------------------------------------------------------------------------------------------------
%   normal (should be       5.0                 6.0                 4.5                    6.0
%   about 5%)
%   t, 5 degrees of         69.0                95.0                80.0                   97.0
%   freedom
%   t, 3 degrees of         95.0                100.0               99.0                   100.0
%   freedom
%   skewed (chi-squared     100.0               100.0               100.0                  100.0
%   with 4 degrees of
%   freedom, centered)
%   5% of the records with  92.0                100.0               96.0                   100.0
%   4 times the sd
%   uniform                 98.0                100.0               100.0                  100.0
%
% The mean of these data is $5x_1 + 3x_2$ with $x_1, x_2, x_3$ uniform, the noise has variance 1, and the models have one chain. There were 200 data
% sets with normal noise and 100 with each other noise. The standard error is at most 1.7 points for normal noise and 4.6 otherwise.

%% Constant variance
% |checkAssumptionHomoskedasticity| takes the training data, which a model does not keep, and tests in three ways whether the noise has the same
% variance everywhere. It draws the residuals against the fitted values:

variance = checkAssumptionHomoskedasticity(bart_machine_cv, X, 'Seed', 1);
t = variance.Table;
disp(t);
check(981, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%%
% |df| is the number of linearly independent predictors after the factors are made dummies for the first test, and 2 for the second. The spread of the
% residuals should not change with the fitted values, and here it does not visibly. A plot shows a fan plainly, but not every kind of non-constant
% variance. The three tests each look for a different kind:
%
% * |breusch_pagan|, Koenker's (1981) studentized form of the Breusch-Pagan test: $nR^2$ of the least-squares regression of the squared residuals on the predictors, which has a $\chi^2$ distribution with as many degrees of freedom as linearly independent predictors under constant variance. It sees variance that changes linearly with the predictors, and is robust to non-normal noise.
% * |white|, the special form of White's (1980) test: the same with the fitted values and their squares in place of the predictors. It sees variance that follows the mean, as a fan does.
% * |bart|, a permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-$R^2$, with the same model fitted to permuted squared residuals, as the test of all covariates does (see _Does a variable matter?_). It sees variance that depends on the predictors in any way, also on a predictor that is not in the mean, at the cost of |'NumPermutations'| short fits.
%
% On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.
%
% The tests use the model's in-sample residuals. Residuals of models of the other folds, |'Residuals', 'out_of_fold'|, seem the better choice, as those
% in the sample are shrunk toward zero, but a study of the error rates (|calibration/heteroskedasticity/| in the repository) showed the opposite: under
% constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of
% the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not.
% The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find
% variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.
%
% The shares of rejections at the 5% level, by Breusch-Pagan / White / BART:
%
% * constant variance, which should give about 5%, with in-sample residuals: 5.5 / 5.0 / 4.0% with $n = 200$, and 3.0 / 4.0 / 2.5% with $n = 500$;
% * the same with out-of-fold residuals: 9.5 / 8.0 / 12.5% with $n = 200$, and 5.0 / 6.0 / 5.5% with $n = 500$;
% * a fan, $\sigma = 0.05 + 2.5x_1^2$: 100 / 99 / 90% with $n = 200$, and 100 / 100 / 100% with $n = 500$;
% * linear in $x_1$, $\sigma = 0.5 + x_1$: 97 / 87 / 47% with $n = 200$, and 100 / 100 / 61% with $n = 500$;
% * U-shaped in $x_1$, $\sigma = 0.2 + 2|x_1 - 0.5|$: 10 / 74 / 59% with $n = 200$, and 8 / 98 / 89% with $n = 500$;
% * U-shaped in $x_3$, which is not in the mean, $\sigma = 0.2 + 2|x_3 - 0.5|$: 10 / 4 / 69% with $n = 200$, and 7 / 4 / 89% with $n = 500$.
%
% The mean of these data is $5x_1 + 3x_2$ with $x_1, x_2, x_3$ uniform, the models have the default settings and one chain, and the BART test has 39
% permutations. There were 200 data sets for each $n$ under constant variance, and 100 for each design and $n$ otherwise; the other designs have
% in-sample residuals.
%
% Choosing |'Heteroskedastic', true| because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
% heteroskedasticity when $n$ is small. Since the heteroskedastic model contains the model with one $\sigma^2$, fitting it whenever prediction intervals
% matter is a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.
%
% Cross-validation can make the choice between one $\sigma^2$ and a varying one (since version 2.4.0): |'HeteroskedasticCvs'| compares both kinds of
% models by their out-of-fold log predictive density. In a study on simulated and real data (|calibration/cv_log_density| in the repository) it took the
% heteroskedastic model in every replicate where the noise varied clearly, in 25% where it varied little and in 1% where it was constant, and the 95%
% prediction intervals covered 93% of the responses in the third of the rows with the most noise, against 85% with one $\sigma^2$.
%
% The predicted mean can get worse or better. Where a small group of rows has responses far from the rest, the heteroskedastic model can explain them by
% a large noise variance instead of a jump of the mean, and then gives them little weight. At the same settings its held-out RMSE was about 20% to 25%
% higher on 2 of 10 real data sets and 29% lower on another, so compare the RMSE of both kinds of model when the predicted mean matters. A smaller
% |'VariancePriorSd'| (since version 2.4.0) can then help. It is the prior standard deviation of $\log s^2(\mathbf{x})$, 1.5 by default, so that
% $s(\mathbf{x})$ lies a priori with a probability of about 95% within a factor of $\exp(1.5) = 4.5$ of the prior estimate of $\sigma$; a smaller value
% pulls $s(\mathbf{x})$ towards a constant. In a study on 78 problems (|calibration/variance_prior_sd|) the held-out RMSE at 0.75 was 5% lower than at
% 1.5 on average and 2% lower on the real data sets, but the 95% prediction intervals covered 92.8% instead of 94% of the responses in the third of the
% rows with the most noise.
%
% For a positive, right-skewed response, a model of its logarithm is another remedy (see _Transforming the response_). The heteroskedastic model is not
% for a response with many equal values, such as many zeros: where all responses of a region are equal, $s(\mathbf{x})$ can shrink to almost 0 there,
% and new responses that differ then have practically no density (|calibration/hetero_noise_collapse|). Use a hurdle model (see _Responses with many
% zeros_), a model of counts (see _Counts_) or, for few ordered levels, an ordinal model (see _Ordinal responses_).

%% Independence of the rows
% BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
% on each other, which only the user knows. |checkAssumptionIndependence| takes three kinds, each with a value per training row:
%
% * |'Order'|, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the Durbin-Watson statistic (Durbin and Watson 1950);
% * |'Groups'|, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The statistic is the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups;
% * |'Coordinates'|, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).
%
% For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
% to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
% Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
% (|calibration/independence/| in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
% 100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
% out.
%
% R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
% against those of its neighbours. The toolbox draws nothing here: |checkAssumptionIndependence| gives the tests and the residuals.
%
% The automobile data have no order, but cars of the same body style could share something that the predictors miss:

byBodyStyle = checkAssumptionIndependence(bart_machine_cv, 'Groups', X.body_style, 'Seed', 1);
t = byBodyStyle.Table;
disp(t);
check(1119, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%%
% There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
% for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:

schools = readCsv(fullfile(DATA, 'independence_groups.csv'));
X_students = rmfield(schools, {'school', 'score'});
students = bartmachine.bartMachine(X_students, schools.score, 'Seed', 7, 'NumChains', 1);
bySchool = checkAssumptionIndependence(students, 'Groups', schools.school, 'Seed', 7);
t = bySchool.Table;
disp(t);
check(1133, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%%
% Both tests reject, each with the smallest $p$ value its permutations allow. The remedy is a random intercept for each school (|'RandomIntercepts'|),
% which needs the school as a column of the training data. On every fifth student, held out, it predicts much better:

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

%%
% The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:

[X_days, ozone] = withoutField(readCsv(fullfile(DATA, 'independence_order.csv')), 'ozone');
dayModel = bartmachine.bartMachine(X_days, ozone, 'Seed', 8, 'NumChains', 1);
byDay = checkAssumptionIndependence(dayModel, 'Order', 1:200, 'Seed', 8);
t = byDay.Table;
disp(t);
check(1176, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%%
% And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:

landPlots = readCsv(fullfile(DATA, 'independence_coordinates.csv'));
land = bartmachine.bartMachine(rmfield(landPlots, {'east', 'north', 'yield'}), landPlots.yield, 'Seed', 8, 'NumChains', 1);
byPlace = checkAssumptionIndependence(land, 'Coordinates', [landPlots.east, landPlots.north], 'Seed', 8);
t = byPlace.Table;
disp(t);
check(1191, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%%
% Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
% the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
% a drift or a surface; bartMachine has no model of autocorrelated noise.
%
% This table has the percentage of data sets in which each test rejected at the 5% level in the study named above:
%
%   Structure    Test              Independent,  Independent,  Strong, n =  Strong, n =  Weak, n =  Weak, n =
%                                  n = 200       n = 500       200          500          200        500
%   ---------------------------------------------------------------------------------------------------------
%   order        durbin_watson     4.5           6.5           100          100          72.6       98.6
%   order        ljung_box         4.0           5.5           100          100          35.8       83.5
%   order        bartₒrder         4.5           4.5           99           100          44.5       59.0
%   groups       groups            4.0           3.5           97           100          32.0       63.3
%   groups       bart_groups       4.5           3.0           94           100          28.3       55.1
%   coordinates  moransᵢ           6.5           2.5           100          100          75.1       98.4
%   coordinates  bart_coordinates  1.5           5.0           98           100          61.8       93.9
%
% Independent noise should give about 5 (200 data sets). Strong dependence (100 data sets) is an autocorrelation of 0.5, an intraclass correlation of
% 0.2, and a spatial Gaussian process with half of the variance. Weak dependence (1,000 data sets) is 0.2, 0.05 and a fifth of the variance. The
% standard error is at most 1.8 points for independent noise, 2.4 for strong and 1.6 for weak dependence. For these designs the first test of each
% structure was the most powerful; the BART tests are meant for other shapes too, such as a drift in time, which the designs do not contain.

%% Convergence of the sampler
% BART also needs its Gibbs sampler to converge. R's |plot_convergence_diagnostics| draws four plots, and so does |plotConvergenceDiagnostics|: the
% draws of $\sigma^2$ by iteration (top left: the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band), the
% share of accepted Metropolis-Hastings proposals in each iteration (top right), and the average number of nodes and the average depth of the trees in
% each kept draw (bottom):

plotConvergenceDiagnostics(bart_machine_cv);

%%
% Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.

%% Multiple chains
% |'NumChains'| sets the number of chains. Each has its own burn-in of |'NumBurnIn'| iterations and draws |NumSamples / NumChains| (rounded up) samples,
% which are pooled. With |'DispersedStarts', true|, each chain starts from trees drawn from the tree prior instead of from stumps, so that the chains
% start in different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al. (2024) show
% that the number of iterations the BART sampler needs to reach the region of high posterior probability grows with $n$, and that splitting a fixed
% budget of draws among several chains lowers the RMSE and improves the coverage of credible intervals.
%
% We illustrate with the Friedman function (equation (6) below) with $n = 500$ and $p = 10$ predictors, five of which are noise (drawn by R with
% |set.seed(12)|). |convergence| gives the rank-normalized split $\hat{R}$ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the
% draws of $\sigma^2$:

[X_fr, y_fr] = withoutField(readCsv(fullfile(DATA, 'friedman_chains.csv')), 'y');
bart_machine_fr = bartmachine.bartMachine(X_fr, y_fr, 'NumChains', 4, 'DispersedStarts', true, 'Seed', 1);
c = convergence(bart_machine_fr);
fprintf('4 chains of %d post burn-in draws each\nsigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f\n', bart_machine_fr.NumSamples / 4, ...
        c.Rhat, c.EssBulk, c.EssTail);
check(1321, 'sigsq_rhat', c.Rhat); check(1321, 'sigsq_ess_bulk', c.EssBulk); check(1321, 'sigsq_ess_tail', c.EssTail);

%%
% |bartMachineConvergenceDiagnostics|, R's |bart_machine_convergence_diagnostics|, computes the same for the number of leaves of the sum of trees in
% each iteration and for the posterior draws of $f(\mathbf{x})$ at 50 evenly spaced training rows (from the training data, which a model does not keep),
% and for each quantity the largest Geweke $|z|$ over the chains, a within-chain test that compares the mean of the first 10% of a chain's draws with
% the mean of its last 50%, and so works even with a single chain. Its text is R's |print()| of them:

diagnosticsFr = bartMachineConvergenceDiagnostics(bart_machine_fr, X_fr);
disp(diagnosticsFr);
frResults = diagnosticsFr.Results;
frLeaves = frResults.quantity == 2;
check(1321, 'num_leaves', [frResults.rhat(frLeaves), frResults.ess_bulk(frLeaves), frResults.ess_tail(frLeaves)]);
check(1321, 'f_x_max_rhat', max(frResults.rhat(frResults.quantity == 3)));

%%
% Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so $\hat{R}$ is often
% above 1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error
% on held-out data. In our calibration study (4 chains of the default lengths) the largest $\hat{R}$ of a fit, over $\sigma^2$, the number of leaves and
% $f(x)$, had a median of 1.8 and 1.3 in two collections of real regressions and of 1.15 in binary classification. No value separates good fits from bad
% ones. Worry if the predictions you report, or the held-out error, change noticeably with the seed, and then use more chains or more draws. The plot of
% the draws of $\sigma^2$ shows their slow descent in the first chain:

plotConvergenceDiagnostics(bart_machine_fr);

%%
% Successive draws of a chain are strongly autocorrelated. With |'Thin', 20|, a chain runs 20 iterations after its burn-in for every draw it keeps, so
% that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
% trees and the prediction time do not change:

bart_machine_thin = bartmachine.bartMachine(X_fr, y_fr, 'NumChains', 4, 'DispersedStarts', true, 'Thin', 20, 'Seed', 1);
c = convergence(bart_machine_thin);
fprintf('sigsq: rhat %.2f, ess_bulk %.2f, ess_tail %.2f\n', c.Rhat, c.EssBulk, c.EssTail);
check(1471, 'sigsq', [c.Rhat, c.EssBulk, c.EssTail]);

%%
% The first two rows of its |bartMachineConvergenceDiagnostics|, as R's vignette shows them:

diagnosticsThin = bartMachineConvergenceDiagnostics(bart_machine_thin, X_fr);
thinResults = diagnosticsThin.Results;
fprintf('             rhat ess_bulk ess_tail\n');
fprintf('sigsq       %5.2f %8.2f %8.2f\n', thinResults.rhat(1), thinResults.ess_bulk(1), thinResults.ess_tail(1));
fprintf('num_leaves  %5.2f %8.2f %8.2f\n', thinResults.rhat(2), thinResults.ess_bulk(2), thinResults.ess_tail(2));
check(1471, 'num_leaves', [thinResults.rhat(2), thinResults.ess_bulk(2), thinResults.ess_tail(2)]);

%%
% The rows are $\sigma^2$ and the number of leaves. The $\hat{R}$ of the number of leaves fell from 1.29 to 1.05 and that of $\sigma^2$ stayed at about
% 1.17 (1.18 without thinning), and the effective sample sizes rose (from 16 and 11), with the same 1,000 draws. The chains still do not agree fully, so
% thinning does not replace a longer burn-in. With |'NumWarmStart', 5|, the first 5 burn-in iterations instead draw every tree from the root down,
% scoring the split values of all predictors (He and Hahn 2023), which can be a much faster way to a good start.
%
% Chains that all start from stumps could in principle agree and still share the same bias. In our study on the data sets of _Calibration and other
% packages_, however, chains started from stumps forgot their start within about 25 iterations, and |'DispersedStarts', true|, used here, neither
% improved accuracy nor made non-convergence more visible.
%
% A longer burn-in brings the chains to the posterior, but that posterior need not predict better. On Friedman data with $n = 200$ and the defaults,
% $\sigma^2$ keeps falling for 10,000 to 25,000 iterations and then stays near 0.56, although the true $\sigma^2$ is 1 (eight chains of 200,000
% iterations, chain means 0.52 to 0.59). The trees do not grow meanwhile (about 124 leaves in all throughout); they fit more of the noise. This is the
% posterior of the model, not a fault of the sampler: the sampler passes an exact check of $\sigma^2$ and of several trees on a small problem, and the R
% packages dbarts and BART drift the same way, to a level that depends on the candidate split values (dbarts 0.69 with its grid of 100 cut points and
% 0.61 with all data values as cut points, bartMachine 0.67 with |'NumCuts'| of 100).
%
% Over 20 such data sets, 20,000 burn-in iterations instead of 250 lowered the mean of $\sigma^2$ from 0.96 to 0.59 and the coverage of 95% prediction
% intervals from 0.964 to 0.922 (standard error of the difference 0.005), and made the RMSE of $f$ 2.5% worse. With $n = 1{,}000$ the RMSE was 13.5%
% worse and the coverage fell from 0.972 to 0.940 (10 data sets; BART on one of them: 18% worse). With $n = 200$, 200 trees or the more informative
% prior on $\sigma^2$ of $\nu = 10$ and $q = 0.75$ made the burn-in matter little (coverage 0.958 and 0.955, and 0.980 and 0.972), but not with
% $n = 1{,}000$ (RMSE 9% and 11% worse). So the default burn-in of 250 iterations is not raised: a large $\hat{R}$ of $\sigma^2$ at the default chain
% lengths is expected, and what to check is the held-out error and the coverage. The code and results are in the repository, |calibration/sigma_drift/|.
% Why bartMachine does not find the end of the burn-in by itself, and what to do instead, is told on <https://kapelner.github.io/bartMachine/articles/burn-in.html a page for all
% languages>.
%
% Where 250 iterations are far too few, the start from good trees (|'NumWarmStart', 5|) helped as much as thousands more or beyond that: on a data set
% with 1,000 predictors, of which three matter, the RMSE fell from 7.1 to 1.3, against 5.3 with 2,000 burn-in iterations.
%
% Whether a longer burn-in helps on your data, cross-validation can tell. We compare 250, 1,000 and 4,000 burn-in iterations on 1,000 records of ten
% predictors, for two responses: the smooth Friedman function, and a function with jumps and little noise. Every value gets the same five folds
% (|'FoldsVec'|), in which the rows take turns. The data are simulated by R and read from a file. The errors are out-of-fold RMSEs:

burn = readCsv(fullfile(DATA, 'burn_in.csv'));
XBurn = withoutField(withoutField(burn, 'smooth'), 'jumps');
burnIn = [250 1000 4000];
folds = mod(0:999, 5) + 1;
responses = {'smooth', 'jumps'};
fprintf('%6s%6d%6d%6d\n', '', burnIn);
for i = 1:2
    burnRmse = zeros(1, 3);
    for j = 1:3
        cv = bartmachine.kFoldCv(XBurn, burn.(responses{i}), struct(), 'FoldsVec', folds, 'NumBurnIn', burnIn(j), 'NumChains', 4, 'Seed', 1);
        burnRmse(j) = cv.rmse;
    end
    check(1413, responses{i}, burnRmse);
    fprintf('%-6s%6.3f%6.3f%6.3f\n', responses{i}, burnRmse);
end

%%
% For the smooth function, 4,000 iterations were the worst choice; for the one with jumps, 1,000 beat 250. Both results came back with three more seeds.
% The small difference between 250 and 1,000 for the smooth function did not: it changed its sign. So trust a difference only if it comes back with
% another seed.

%% Building in the background
% Long chains on a large data set can take minutes or hours. The engine can run them on threads of its own, so MATLAB need not wait for the model: you
% can see how far it is, end it early once there are enough draws, or do something else in the meantime. These are the functions for it, in the order in
% which you may need them:
%
% * |bartmachine.bartMachine| with |'Wait', false| starts the chains and returns at once.
% * |bartMachineProgress| tells how many draws there are, how long the rest will take and how well the chains agree so far.
% * |bartMachineWatch| plots the draws and renews the plot until the build has ended.
% * |bartMachineStop| ends the chains early and keeps their draws.
% * |bartMachineWait| waits for the end and returns the model.
%
% We build the same model of the automobile data twice: once we let it end by itself, and once we stop it by hand. With |'Thin', 100| each chain runs
% for 100,250 iterations, which gives us some seconds to watch.

%% A natural end
% The call returns after a moment, long before the draws are made:

start = @() bartmachine.bartMachine(X, y, 'NumSamples', 4000, 'Thin', 100, 'NumChains', 4, 'Seed', 1, 'Wait', false);
naturalBuild = start();

%%
% |bartMachineProgress| can be called at any time. Here we look every two seconds until the chains are done:

done = false;
while ~done
    pause(2);   % ... do something else ...
    now_ = bartMachineProgress(naturalBuild);   % now_.Progress, now_.NumSamplesCompleted, now_.Convergence, ...; 'Verbose', true prints R's message
    done = now_.Done;
end

%%
% The build also has a text for each look, the one that R prints. These were R's first and last:
%
%   833 / 4000 draws after the burn-in, 21.1% of the iterations in 2 seconds.
%   Estimated time until completion: 8 seconds.
%   Split R-hat (ESS): f(x) 1.036 (177), sigma^2 1.025 (269); 4 chains of 201 draws.
%   Sampling error of the mean prediction: 0.000047 of the variance of y (4 chains).
%   ...
%   4000 / 4000 draws after the burn-in, 100% of the iterations in 10 seconds (done).
%   Split R-hat (ESS): f(x) 1.009 (867), sigma^2 1.005 (1188); 4 chains of 1000 draws.
%   Sampling error of the mean prediction: 0.0000076 of the variance of y (4 chains).
%
% What a start in the background returns is not yet a model: the fitted values and errors are calculated from all the draws, so there is nothing to
% predict with before |bartMachineWait| has given the model. Instead of looking again and again, we could have called it at once. If you interrupt it,
% only the waiting ends: the model is still being built.

natural = bartMachineWait(naturalBuild);

%% Convergence in the meantime
% The last two lines of each message are about the draws made after the burn-in so far. The first gives the split $\hat{R}$ and the effective sample
% size (ESS) of _Multiple chains_, with the same number of draws from every chain: for $f(\mathbf{x})$ at 50 training rows, of which it shows the
% largest $\hat{R}$ and the smallest ESS, and for $\sigma^2$. The second is the sampling error of the mean prediction. When the build is done, as in the
% last message above, the $\hat{R}$ of $f(\mathbf{x})$ and the sampling error are those of the summary of the model. (While a long build runs, $\hat{R}$
% is of at most 20,000 of its draws.)

naturalValues = summaryValues(natural);
fprintf('rhat %.6e, sampling_error %.6e\n', naturalValues.rhat, naturalValues.sampling_error);
check(1588, 'rhat', naturalValues.rhat); check(1588, 'sampling_error', naturalValues.sampling_error);

%%
% |bartMachineProgress| also returns these numbers. |bartMachineWatch| plots the draws of $\sigma^2$ so far and renews the plot every five seconds until
% the build has ended:

build = bartmachine.bartMachine(X, y, 'NumSamples', 4000, 'NumChains', 4, 'Seed', 1, 'Wait', false);
bartMachineWatch(build);

%%
% The figure is its last plot: $\sigma^2$ by iteration, one line per chain. The gray line marks the end of the burn-in, and the subtitle gives the
% $\hat{R}$ and the effective sample size of the draws after it. While the chains run, the lines grow to the right. These chains are not thinned, so
% their 1,000 draws each agree less well ($\hat{R}$ of $f(\mathbf{x})$ 1.31) than those of the model above, which are 100 iterations apart. Interrupting
% the watching does not end the build.
%
% These numbers only inform; nothing stops by itself. The sampling error does not see what is left of the burn-in. A small $\hat{R}$ does not prove
% convergence, and a large one, which is common for BART, does not mean that the model predicts badly. In our study, rules that ended the burn-in by the
% convergence of the chains hardly ever ended it except where the chains were already good after 250 iterations, and where they did not, the longer
% burn-in made the predictions worse for one function and better for another (the <https://kapelner.github.io/bartMachine/articles/burn-in.html page on the
% burn-in> has these studies). If you stop when $\hat{R}$ looks good, that is optional
% stopping: the $\hat{R}$ of the stopped model is then too optimistic.

%% A manual stop
% The same model again, but now we do not have the patience:

manualBuild = start();
pause(2);
bartMachineStop(manualBuild);
manual = bartMachineWait(manualBuild);
assert(manual.NumSamples > 0 && manual.NumSamples < 4000);

%%
% The draws made after the burn-in stay, the same number from every chain: those that are a little behind first catch up with the furthest one. Chains
% that are less than half as far, such as those still waiting for a free core, are left out. A model that is stopped during the burn-in has no draws, so
% |bartMachineWait| then gives an error.

%% The two models
% The model that ended by itself has all 4,000 draws. Here are their number, the $\hat{R}$ and the effective sample size of $\sigma^2$, and the error in
% the training data:

c = convergence(natural);
fprintf('draws %d, rhat %.2f, ess_bulk %.2f, rmse_train %.3f\n', natural.NumSamples, c.Rhat, c.EssBulk, naturalValues.rmse);
check(1657, 'natural', [natural.NumSamples, c.Rhat, c.EssBulk, naturalValues.rmse]);

%%
% When R's vignette was made, the model that was stopped had 880 draws, about a fifth, an $\hat{R}$ of 1.02 and an effective sample size of 314, and the
% same error in the training data. So its intervals are a little less precise. How many draws there are at a manual stop depends on how fast the
% computer is and on when you stop, so this page does not print them. But a stopped model is not lost to reproducibility: it is exactly the one that a
% run with that many draws gives.

manualValues = summaryValues(manual);
again = bartmachine.bartMachine(X, y, 'NumSamples', manual.NumSamples, 'Thin', 100, 'NumChains', manualValues.num_chains, 'Seed', 1);
same = isequal(predict(again, X), predict(manual, X));
fprintf('the same predictions: %d\n', same);
check(1681, 'same', same);

%%
% Four more things are good to know:
%
% * A model can be saved when |bartMachineWait| has returned it, not while it is built. The chains end with the program.
% * The threads of the chains are those of the call that started them. Leave one or two cores free if you want to go on working in the meantime.
% * Building in the background works for the other kinds of models too: responses with more than two classes, the cross-validation of hyperparameters and the models of _Models built on the fits_. If a model has several forests, a stop leaves all of them with the same draws. Where one step needs the result of another, a stop before the last step is an error, because there is nothing to use yet: the folds of a cross-validation come before the final model, and the propensity scores before the effects.
% * Only |bartmachine.kFoldCv| cannot run in the background: it returns errors, not a model, and some of the folds alone would give none.

%% Credible intervals and prediction intervals
% If we believe the priors and the model, the posterior draws give the approximate posterior distribution of $f(\mathbf{x})$, and their quantiles are
% _credible intervals_ for the conditional expectation of $y$. _Prediction intervals_ for a new response add the noise: given a posterior sample, a new
% response is normal around its prediction with that sample's $\sigma^2$, so the posterior predictive distribution is a mixture of as many normal
% distributions as there are samples, and the interval has its quantiles as ends. For the 100th automobile:

ci = calcCredibleIntervals(bart_machine_cv, rowsOf(X, 100), 'ConfLevel', 0.95);
pi_ = calcPredictionIntervals(bart_machine_cv, rowsOf(X, 100), 'ConfLevel', 0.95);
fprintf('credible interval   %.2f %.2f\nprediction interval %.2f %.2f\n', ci, pi_);
check(1725, 'ci', ci); check(1733, 'pi', pi_);

%%
% Both return a matrix with a row per row of the data and its lower and upper ends. The prediction interval is wider, as it has the noise too.
% |bartMachineGetPosterior| returns the draws themselves, a row per row of the data and a column per draw, from which any posterior summary can be
% computed.
%
% How often do the intervals contain their target? When $f$ is known this can be checked: a credible interval should be compared with the true
% $f(\mathbf{x})$, a prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and
% 10,000 new observations (drawn by R with |set.seed(13)|):

testData = readCsv(fullfile(DATA, 'friedman_intervals_test.csv'));
[X_test, y_test] = withoutField(testData, 'y');
[X_test, f_test] = withoutField(X_test, 'f');
ci = calcCredibleIntervals(bart_machine_fr, X_test);
pred = calcPredictionIntervals(bart_machine_fr, X_test);
coverage = [mean(ci(:, 1) <= f_test & f_test <= ci(:, 2)), mean(pred(:, 1) <= y_test & y_test <= pred(:, 2))];
fprintf('credible intervals that contain f(x): %.4f\nprediction intervals that contain y: %.4f\n', coverage);
check(1771, 'coverage', coverage(1)); check(1778, 'coverage', coverage(2));

%%
% The 95% credible intervals contain the true $f(\mathbf{x})$ for 97.33% of the new observations, and the 95% prediction intervals contain the new
% response for 97.05%. The plots show the first 500 of them, against the true $f(\mathbf{x})$ and against $y$; a blue dot is a value inside its
% interval, a red cross one outside:

plotYVsYhat(bart_machine_fr, rowsOf(X_test, 1:500), f_test(1:500), 'Intervals', 'credible', 'InSample', false);
plotYVsYhat(bart_machine_fr, rowsOf(X_test, 1:500), y_test(1:500), 'Intervals', 'prediction', 'InSample', false);

%%
% *Use several chains for intervals.* With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
% of the Friedman function, 95% credible intervals from one chain contained the true $f(\mathbf{x})$ only 91% of the time for $n = 250$ and 86% for
% $n = 1{,}000$; with four chains and the same number of draws, 98% and 97%. In R a model has one chain per core unless |num_chains| is set; in this
% toolbox one per thread. Set |'NumChains', 4| or more whenever intervals matter; the chains do not need several threads, although they run faster on
% them.
%
% In the sample, prediction intervals cover too often, since the model was fit to the same responses; that is why new observations are used here.
% _Calibration and other packages_ reports the coverage over many data sets. One chain explores only part of the posterior, and the larger the data set,
% the smaller that part. With one chain, prediction intervals also covered somewhat too little (92% and 94%, against 96% and 97% with four chains).

%% Checking the predictions
% The checks of _Assumption checking_ ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be
% trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model
% is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third
% judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings
% (and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. A model does not keep its
% training data, so the checks take them again. A result has R's tables, R's text, which is what it prints, and R's plot.

%% Calibration
% If the predictive distribution is right, a central interval of _every_ level contains the share of the responses that it states, not only the one of
% 95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0
% and 1 (Gneiting, Balabdaoui and Raftery 2007). |checkCalibration| computes the PIT of every row and tests its uniformity. For the cross-validated
% model of the automobile data:

calibration = checkCalibration(bart_machine_cv, X, 'Seed', 1, 'Plot', false);
disp(calibration)
t = calibration.Table;
check(1874, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%%
% The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. |location| is positive if the
% responses are higher than predicted, |spread| is positive if the intervals are too narrow and negative if they are too wide, and |omnibus| is the sum
% of the three squares. |coverage| tests whether the 90% intervals hold equally for small and for large predictions; the table below the tests has their
% coverage in four groups by the size of the prediction. None of the tests finds anything here: the 50%, 80% and 95% intervals of the held-out rows
% contain 53.1%, 81.2% and 91.9% of the prices.
%
% The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise or nonparametric errors, where a
% test of normal residuals does not apply, and for counts. Models of a quantile have no predictive distribution and are refused. We use counts to show a
% model that fails. |bartmachine.bartMachineCount| fits Poisson and negative binomial models with the log-linear BART of Murray (2021). The data below,
% 400 counts drawn by R with |set.seed(1)| (in |data/counts.csv|), vary more than a Poisson distribution allows:

[X_count, y_count] = withoutField(readCsv(fullfile(DATA, 'counts.csv')), 'y');
poisson = bartmachine.bartMachineCount(X_count, y_count, 'Seed', 1, 'NumThreads', 4);
negativeBinomial = bartmachine.bartMachineCount(X_count, y_count, 'Family', 'negative_binomial', 'Seed', 1, 'NumThreads', 4);
calibration = checkCalibration(poisson, X_count, 'Seed', 1);
disp(calibration)
t = calibration.Table;
check(1903, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
checkCalibration(negativeBinomial, X_count, 'Seed', 1);

%%
% The large positive |spread| says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
% the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has $p = 0.90$, and the 95% intervals contain 94%.
%
% In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
% follow the dashed line. The last panel has the share of the responses in the 90% interval for each group of predictions, which should be near 90% in
% all of them. The Poisson model's intervals are too narrow at every level.
%
% Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
% model with one $\sigma^2$ are when the noise changes with a predictor. |coverage| finds this where the noise changes with the size of the prediction;
% the tests of _Constant variance_ look for it in the predictors too. In a small simulation in R (60 data sets of 300 rows per model;
% |calibration/model_diagnostics/| in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5% level and found
% overdispersed counts always.

%% Simulated against observed responses
% A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
% statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, |checkPosteriorPredictive| gives:

predictive = checkPosteriorPredictive(poisson, X_count, 'Seed', 1, 'Plot', false);
disp(predictive)
t = predictive.Table;
check(1969, 'table', [t.observed, t.mean, t.lower, t.upper, t.p_value, t.num_draws]');

%%
% The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
% (smallest $p$-value 0.79). |'Statistics'| takes other choices, also a function of yours. By default the simulated responses are in sample, since
% out-of-fold ones, which need |'KFolds'| fits, found the same faults about equally often in the simulation.
%
% To choose between models that differ in their noise, |logPredictiveDensity| adds up the logarithms of the densities that the models of the other folds
% give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:

densities = {logPredictiveDensity(poisson, X_count, 'Seed', 1), logPredictiveDensity(negativeBinomial, X_count, 'Seed', 1)};
for i = 1:2, disp(densities{i}), end
densityRow = @(t) [t.log_density, t.se, t.mean, t.n];
check(1989, 'table', [densityRow(densities{1}.Table), densityRow(densities{2}.Table)]);

%%
% The same seed gives both models the same folds, so the two can be compared row by row: |Pointwise| of a result has the log density of every one. The
% negative binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling
% (Vehtari, Gelman and Gabry 2017), whose weights can be unstable for models as flexible as BART.

%% Where the model is wrong
% A model can be calibrated on the whole and still predict too low in one part of the data. |checkSystematicErrorRegions| fits a small tree to the
% held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
% same tree is fitted to the errors with random signs. For the automobile data no region stands out (all $p \geq 0.865$). In the next example, the model
% is given only one of three predictors. The response, in |data/error_regions.csv| (500 rows drawn by R with |set.seed(1)|), is $2 x_1$ plus 3 where
% $x_2 > 0.8$ and $x_3 > 0.7$, plus standard normal noise:

[X_region, y_region] = withoutField(readCsv(fullfile(DATA, 'error_regions.csv')), 'y');
x1Only = struct('x1', X_region.x1);
withoutX2X3 = bartmachine.bartMachine(x1Only, y_region, 'Seed', 1, 'NumThreads', 4);
regions = checkSystematicErrorRegions(withoutX2X3, x1Only, 'SearchIn', X_region, 'Seed', 1, 'Plot', false);
t = regions.Table;
fprintf('%29s %3s %10s %7s\n', 'region', 'n', 'mean_error', 'p_value');
for i = 1:numel(t.n), fprintf('%29s %3d %10.7f %7.3f\n', t.region{i}, t.n(i), t.mean_error(i), t.p_value(i)); end
check(2011, 'table', [t.n, t.mean_error, t.p_value]');

%%
% The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. |checkCalibration| finds nothing wrong with
% this model (omnibus $p = 0.33$): its $\sigma^2$ takes in what the mean leaves out. |'SearchIn'| is what finds the region, as the errors do not depend
% on the model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors that are symmetric
% about 0. For others it is approximate: with a right model, the smallest $p$-value was below 0.05 in 13% of the simulated data sets for a binary
% response and in 10% for negative binomial counts, so for these take the regions as a hint.

%% New rows far from the training data
% Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
% is an extrapolation. |checkExtrapolation| computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
% training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
% index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
% cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:

newCars = rowsOf(X, 1:3);
newCars.horsepower = [100; 200; 600];
newCars.width = [66; 66; 90];
extrapolation = checkExtrapolation(bart_machine_cv, X, newCars, 'Plot', false);
disp(extrapolation)
t = extrapolation.Table;
check(2042, 'table', [t.dissimilarity, t.nearest]');

%%
% The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
% narrow its interval.

%% Understanding a model
% This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
% depend on them.

%% Variable importance
% Which variables are most important? The _inclusion proportion_ of a predictor is the share of the splitting rules, among all those of the posterior
% draws of the trees, that split on it. It varies from model to model, so R's |investigate_var_importance| averages it over 20 models (here with 20
% trees each and the other settings of the cross-validated model). |bartmachine.investigateVarImportance| builds those models, and |bartmachine.plot|
% draws the averages with 95% confidence intervals:

modelOptions = {'K', 2, 'Nu', 3, 'Q', 0.99, 'NumChains', 4, 'Seed', 1};   % those of bart_machine_cv, besides its number of trees
importance = bartmachine.investigateVarImportance(X, y, 'NumReplicates', 20, modelOptions{:});
bartmachine.plot(importance);

%%
% The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
% predictor, the trees that use it in at least one splitting rule (|'Type', 'trees'|, R's |type = "trees"|), a predictor that a tree splits on many
% times (to fit a nonlinear effect, say) counts once:

vi = bartmachine.investigateVarImportance(X, y, 'Type', 'trees', 'NumReplicates', 5, modelOptions{:});
[shares, order] = sort(vi.Mean, 'descend');   % sort is stable: ties keep the order of the features
for i = 1:5
    fprintf('%-12s %.3f\n', vi.Features{order(i)}, shares(i));
end
check(2104, 'props', shares(1:5)); check(2104, 'names', vi.Features(order(1:5)));

%%
% |getVarCountsOverChain| gives the number of splits on each feature in each posterior draw, and |getVarPropsOverChain| their shares.

%% Tests
% R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
% a set of variables or any variable matters (|cov_importance_test|), and whether a linear model would have captured the relationship
% (|linearity_test|). (The checks of BART's own assumptions are in _Assumption checking_.)

%% Does a variable matter?
% Does $x_j$ affect the response, controlling for the other variables? We record the pseudo-$R^2$ of the model, then permute the column of $x_j$, which
% destroys any relationship between $x_j$ and $y$, build a model of the permuted data and record its "null" pseudo-$R^2$, and repeat. The $p$ value is
% the share of the models, the null ones and the model itself, whose pseudo-$R^2$ is at least as large: if $b$ of $B$ null samples are,
% $p = (b + 1) / (B + 1)$, which is never zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a
% set of covariates, the rows of their columns are permuted together, which keeps the relations between them; to test all covariates, the response is
% permuted instead. The models of the null samples have the settings of the model, including its number of chains.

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
check(2214, 'pvals', pvals);

%%
% |body_style| is a factor: its indicators are permuted together. Neither |width| ($p = 0.98$) nor |body_style| ($p = 0.53$) has a significant effect at
% the 5% level, and the ten most split-on variables together have an effect ($p = 0.03$), but not a strong one, although they clearly matter. Permuting
% |width| leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
% from |length|, |curb_weight|, |wheel_base| and the other size-related predictors. The other reason is the test statistic, the _in-sample_
% pseudo-$R^2$: a model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other
% predictors, can even give the trees more ways to fit the training data. A large $p$ value is therefore no proof that a variable is useless. The test
% of all covariates is extremely significant ($p < 0.01$), as it should be. The plots show the null samples and, as a blue line, the model:

for i = 1:4
    bartmachine.plot(tests{i}, 'Title', names{i});
end

%%
% R's |cov_importance_test| can stop early (|stop_alpha|), as soon as the test cannot reject any more (the sequential $p$ value of Besag and Clifford
% 1991); without an effect this saves most of the time. So can |bartmachine.covImportanceTest| with |'StopAlpha'|. The tests above build all the null
% models, as R's vignette does.
%
% These tests are roughly analogous to those of least squares: that of one variable to the $t$-test, that of a set to the partial $F$-test, and that of
% all covariates to the omnibus $F$-test, without the constraint of linearity. With the ten variables permuted, the median pseudo-$R^2$ is still 0.97,
% against 0.98 without. Their importance is much clearer out of sample, where permuting them raises the RMSE of 10-fold cross-validation by 38% (from
% 0.122 to 0.169). A $p$ value near 1, as for |width|, is no error: a permuted column is unrelated to the other predictors and so can give the trees
% more ways to fit the training data than a predictor that repeats what others say.

%% Is a linear model enough?
% The toolbox can also check an assumption of the _linear_ model: that the response is a linear function of the predictors. R's |linearity_test|,
% |bartmachine.linearityTest| here, fits a linear model, builds a model of its residuals and compares its fit with that of models of null draws of the
% residuals, as the test of all covariates (see _Does a variable matter?_) does. The null draws are not permutations but sign flips: each residual keeps
% its record and its size, divided by $\sqrt{1 - h_i}$ with $h_i$ its leverage, and gets a random sign, and the regression on the design is taken once
% more. If the noise is independent and symmetric about 0, a random sign does not change its distribution, whatever its variance, so the test keeps its
% level when the noise has unequal variances, which permuting the residuals does not (the wild bootstrap, Wu 1986, Mammen 1993; a sign-flip test,
% Hemerik, Goeman and Finos 2020). The scaling gives each record the variance of its noise again (Davidson and Flachaire 2008), and the second
% regression makes the draws orthogonal to the design, as the residuals are (Freedman and Lane 1983); without it the null models fitted the linear trend
% that the draws had, and the test was conservative.

linearity = bartmachine.linearityTest(X, y, 'NumPermutations', 100, 'Seed', 1, 'NumChains', 4);
fprintf('p value: %.8f\n', linearity.PValue);
check(2290, 'pval', linearity.PValue);

%%
% None of the 100 models of null draws predicted them as well as the model of the actual residuals ($p = 1/101$, the smallest $p$ value possible with
% 100 draws): a linear model misses part of the relationship.

%% Partial dependence
% How does $x_j$ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function
%
% $$f_j(x_j) = \mathrm{E}_{\mathbf{x}_{-j}}\left[f(x_j, \mathbf{x}_{-j})\right]$$
%
% is estimated by $\hat{f}_j(x_j) = \frac{1}{n} \sum_{i=1}^n \hat{f}(x_j, \mathbf{x}_{-j,i})$, the average prediction over the training data with $x_j$
% set to a value. As BART has a posterior distribution, each draw gives such an average, and their quantiles are credible bands. R's |pd_plot| evaluates
% it at the 5th, 10th, 20th, ..., 90th and 95th percentiles of the predictor, which |quantile7| computes as R's |quantile| does:

levels = [0.05 0.1 0.2 0.3 0.4 0.5 0.6 0.7 0.8 0.9 0.95];
pdPlot(bart_machine_cv, X, 'horsepower', unique(quantile7(X.horsepower, levels)));
pdPlot(bart_machine_cv, X, 'stroke', unique(quantile7(X.stroke, levels)));
% the means over the draws, as R's: by the engine, which adds in R's order
pd = pdPlot(bart_machine_cv, X, 'horsepower', quantile7(X.horsepower, [0.05 0.95]), 'Plot', false);
prices = exp(bartmachine.internal.reduce(pd.Averages, 2, true))';
fprintf('price at the 5%% and 95%% quantiles of horsepower: %.0f and %.0f\n', round(prices / 10) * 10);
check(2347, 'prices', prices);

%%
% Over most of the range of |horsepower|, the price is predicted to increase by about 2,180 dollars (from 9,390 dollars to 11,580 dollars, the exponentials of the partial
% dependence at the 5th and 95th percentiles), holding all else constant. |stroke| seemed relatively unimportant, and its partial dependence is small,
% yet nonlinear. |pdPlot| also returns the average for every posterior draw (|Averages|, values $\times$ draws), for custom plots; R's |prop_data|, a
% random share of the rows, is a subset of the rows here.

%% Drawing the trees
% The sections above summarize a model over all its trees. The trees themselves can be drawn: with |PrintTreeIllustrations|, a fit draws, after the
% model is built, the trees of every posterior sample side by side into a PNG file in the working directory: |BART_sample_00001.png|,
% |BART_sample_00002.png|, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
% wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
% and four posterior samples:

bartmachine.bartMachine(X, y, 'NumTrees', 3, 'NumSamples', 4, 'NumChains', 1, 'Seed', 10, 'PrintTreeIllustrations', true);
pictures = dir('BART_sample_*.png');
disp({pictures.name}');
[picture, colors] = imread('BART_sample_00001.png');
figure(); image(picture); colormap(colors); axis image off
delete('BART_sample_*.png');

%%
% A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches
% a leaf (blue). A nominal predictor is split through the indicators of its levels, so |wheel_drive_fwd <= 0| sends the cars without front-wheel drive
% to the left. For regression, the value of a leaf is on the scale of the response (here the logarithm of the price), as if its tree were the whole
% model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice ($m - 1$
% times) the middle of the range of $y$, around which every tree is centered. For classification the values are those of the trees on the probit scale.
% For a model that handles missing values, the picture does not show the side to which a split sends them; |extractRawNodeData| returns it, with
% everything else about the nodes.
%
% The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts,
% censoring, heteroskedastic noise), whose picture has the trees of $f$ only, and for the model that the cross-validated fit finally builds. Models of
% more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles) refuse it.

%% Missing data and variable selection
% This section fits models to data with missing values and selects the predictors that matter (the methods are in _Missing data in bartMachine_ and
% _Variable selection by permutation_ above).

%% Incorporating missing data
% bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): with
% |'UseMissingData', true|, a splitting rule sends the rows with a missing value to the left or to the right, or splits on whether the value is missing.
% With |'MissingIndicators', true|, indicators of the missing values are added to the predictors. A model of all 201 automobiles:

automobileAll = readCsv(fullfile(DATA, 'automobile.csv'));
[X, y] = withoutField(automobileAll, 'log_price');
bart_machine = bartmachine.bartMachine(X, y, 'UseMissingData', true, 'MissingIndicators', true, 'Seed', 1, 'NumThreads', 4);
showSummary(bart_machine, 2470);

%%
% The model has the 41 rows with missing values, and $p$ rose from 41 to 50. (For the least-squares estimate of $\sigma^2$ in the summary, a missing
% value is replaced by the mean of its column.) The nine new predictors are a level of |engine_location|, a level of |engine_type| and two levels of
% |fuel_system|, which only the rows with missing values have, and the indicators of the five predictors with missing values:

[Xc, yc] = withoutField(completeRows(automobileAll), 'log_price');
completeModel = bartmachine.bartMachine(Xc, yc, 'NumSamples', 10, 'NumBurnIn', 10, 'Seed', 1);
completeFeatures = completeModel.Features;
newFeatures = bart_machine.Features(~ismember(bart_machine.Features, completeFeatures));
disp(newFeatures)
check(2504, 'names', newFeatures);

%%
% Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
% indicators, and suppose that |curb_weight| and |symboling| of the 20th automobile were unknown:

bart_machine = bartmachine.bartMachine(X, y, 'UseMissingData', true, 'Seed', 1, 'NumChains', 4);
x_star = rowsOf(X, 20);
before = calcCredibleIntervals(bart_machine, x_star);
x_star.curb_weight = NaN;
x_star.symboling = NaN;
after = calcCredibleIntervals(bart_machine, x_star);
fprintf('%.2f %.2f\n', before, after);
check(2537, 'ci', before); check(2545, 'ci', after);

%%
% To impute missing values instead, do so before fitting.

%% Selecting variables
% Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
% 100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the _local_ one if its proportion
% exceeds the $1 - \alpha$ quantile of its own null distribution, the _global max_ one if it exceeds that of the maximum over the predictors of the null
% proportions, and the _global SE_ one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
% predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
% prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
% predictors, which raises the cutoffs until hardly anything is selected. The models on permuted responses have one chain, as in R:

vs = bartmachine.varSelectionByPermute(X, y, 'Model', {'UseMissingData', true, 'Seed', 1, 'NumChains', 1});
rules = {'Local', 'GlobalMax', 'GlobalSe'};
ruleLines = [2575 2585 2591];
for r = 1:3
    chosen = vs.(rules{r});
    [~, which] = ismember(chosen, vs.Features);
    [~, order] = sort(-vs.InclusionProportions(which));   % by their share, largest first
    chosen = chosen(order);
    fprintf('%-10s %s\n', rules{r}, strjoin(chosen, ' '));
    check(ruleLines(r), 'names', chosen);
end

%%
% The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules:

bartmachine.plot(vs, 'NumVarPlot', 30);

%%
% In the top panel, a predictor is selected by the local rule (a solid dot) if its inclusion proportion exceeds the green line, a threshold from its own
% permutation distribution, and not (an open dot) otherwise. In the bottom panel, the red line is the cutoff of the global max rule and the blue lines
% those of the global SE rule: a solid dot passes the first, an asterisk only the second, and an open dot neither.
%
% How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
% (|calibration/inference/var_selection_study.R|, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
% 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
% fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
% 40-65%, where the local rule found 60-90%. The error rates kept to $\alpha$ in every setting. This is a property of the rules, not of their
% implementation (the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection,
% which costs power for weak effects, so the local rule is the one to use when weak effects matter. Not selected does not mean unimportant: a few strong
% predictors take most of the splits and push the others below the cutoffs, however much these matter. To ask whether a predictor matters, use the test
% of _Does a variable matter?_.
%
% Which rule is best depends on how sparse the problem is, which is usually unknown. |bartmachine.varSelectionByPermuteCv| (R's
% |var_selection_by_permute_cv|) chooses the rule by cross-validation on the out-of-sample RMSE (for classification, the number of misclassifications):
% in each of 5 folds, every rule selects predictors without the rows of the fold, and a model of 50 trees of those predictors predicts these rows. The
% best rule then selects from all rows:

vsCv = bartmachine.varSelectionByPermuteCv(X, y, 'Model', {'UseMissingData', true, 'Seed', 1, 'NumChains', 4});
fprintf('best method: %s\nimportant variables: %s\n', vsCv.BestMethod, strjoin(vsCv.ImportantVars, ' '));
check(2638, 'best_method', {vsCv.BestMethod}); check(2638, 'names', vsCv.ImportantVars);

%%
% On these data the best approach, as defined by the out-of-sample error, is the local rule. The models on permuted responses are built in parallel and
% use the settings of the model and its prior on $\sigma^2$; with a seed, the selection is reproducible.

%% Priors and interactions
% This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.

%% Informed prior information on covariates
% Prior information about the predictors can be given as weights (|'CovPriorVec'|), which the engine normalizes into probabilities: covariates believed
% to matter are then proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,
%
% $$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \qquad (7)$$
%
% with 5 predictors that matter and 95 that do not, and $\sigma = 1$: 500 observations for training and 500 for testing (drawn by R with
% |set.seed(11)|). We give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

p = 5; p0 = 95;
prior = [10 * ones(1, p), ones(1, p0)];
[X, y] = withoutField(readCsv(fullfile(DATA, 'friedman_informed_train.csv')), 'y');
[Xtest, ytest] = withoutField(readCsv(fullfile(DATA, 'friedman_informed_test.csv')), 'y');
rmseOf = @(model, X, y) getfield(bartmachine.regressionErrors(y, predict(model, X)), 'rmse');   % by the engine, as R's

bart_machine = bartmachine.bartMachine(X, y, 'Sparse', false, 'Seed', 1, 'NumChains', 4);
bart_machine_informed = bartmachine.bartMachine(X, y, 'CovPriorVec', prior, 'Sparse', false, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n%.6f\n', rmseOf(bart_machine, Xtest, ytest), rmseOf(bart_machine_informed, Xtest, ytest));
check(2731, 'rmse', rmseOf(bart_machine, Xtest, ytest)); check(2740, 'rmse', rmseOf(bart_machine_informed, Xtest, ytest));

%%
% Both models turn off the sparse prior (|'Sparse', false|), which is on by default since bartMachine 2.3.0, so that the weights are the only prior
% information. A correctly informed prior improves the predictions substantially. Which predictors matter is often unknown; with |'Sparse', true| the
% weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on;
% weights given as above are then their prior means:

bart_machine_sparse = bartmachine.bartMachine(X, y, 'Sparse', true, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n', rmseOf(bart_machine_sparse, Xtest, ytest));
check(2758, 'rmse', rmseOf(bart_machine_sparse, Xtest, ytest));

%%
% The posterior means of the weights, which |splitProbabilities| gives (R's |bart_machine_sparse$fit$split_probs|), single out the five predictors that
% matter:

[weights, order] = sort(splitProbabilities(bart_machine_sparse), 'descend');
names = bart_machine_sparse.Features(order(1:7));
for i = 1:7
    fprintf('%-4s %.3f\n', names{i}, weights(i));
end
check(2765, 'weights', weights(1:7)); check(2765, 'names', names);

%%
% By default the weights of the indicators of a factor's levels are divided by the number of levels, so that a factor has the weight of a numeric
% column. With |'FactorOrders', 30|, every factor with more than two levels is represented by 30 numeric predictors instead, each with the levels in a
% random order, so that a split separates two random sets of levels, as in flexBART (Deshpande 2025).
%
% In our experiments the sparse prior lowered the RMSE by a third when 5 of 200 predictors matter, and did no harm when all do. A split on an indicator
% separates one level of a factor from all others, which is slow when there are many levels that behave alike; in simulations with 200 levels
% |'FactorOrders'| lowered the RMSE by about 40%.

%% Interaction effect detection
% Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on $x_j$ we count the rules on
% $x_k$ below it, adding the counts of $(j, k)$ and $(k, j)$. Summed over the trees and the posterior draws, and averaged over 25 models (of 20 trees,
% by |bartmachine.interactionInvestigator|, R's |interaction_investigator|), they show which interactions the model uses. On the Friedman function with
% 10 covariates (500 observations, drawn by R with |set.seed(12)|):

[X, y] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumChains', 4);
pairs = bartmachine.interactionInvestigator(X, y, 'NumReplicates', 25, 'Seed', 1, 'NumChains', 4);
bartmachine.plot(pairs, 'NumVarPlot', 10);

%%
% The interaction between $x_1$ and $x_2$ is by far the most important one: the model finds the single true interaction, $\sin(\pi x_1 x_2)$. The
% segments atop the bars are 95% confidence intervals; |pairs.Mean| and |pairs.Sd| have the numbers. Which of these interactions are _significant_ is
% not addressed here.
%
% Damien, Dellaportas, Polson and Stephens (2013) first considered two variables to interact if both appeared in a tree; here they must appear on one
% downward path. A variable may interact with itself, for instance when the trees fit a linear effect.

%% Interaction constraints
% |'InteractionConstraints'| restricts which predictors may interact: a cell array of groups of columns (names, or numbers from 1). Below splits on
% predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A
% group of one predictor makes its effect additive. In the Friedman function only $x_1$ and $x_2$ interact, so we allow that interaction alone, and
% compare with the default model on 1,000 test observations:

[Xtest, ytest] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_test.csv')), 'y');
bart_machine_constrained = bartmachine.bartMachine(X, y, 'InteractionConstraints', {{'X1', 'X2'}, {'X3'}, {'X4'}, {'X5'}}, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n%.6f\n', rmseOf(bart_machine, Xtest, ytest), rmseOf(bart_machine_constrained, Xtest, ytest));
check(2880, 'rmse', rmseOf(bart_machine, Xtest, ytest)); check(2891, 'rmse', rmseOf(bart_machine_constrained, Xtest, ytest));

%%
% The noise predictors $x_6, \ldots, x_{10}$ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed
% prior does.
%
% A predictor may appear in several groups, and a factor stands for all of its indicators. A group for every predictor alone gives a generalized
% additive model, $\sum_j f_j(x_j)$.

%% Split values from a grid
% By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With |'NumCuts'| it is drawn from a grid of
% that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
% linear effect (drawn by R with |set.seed(2)|):

[Xh, yh] = withoutField(readCsv(fullfile(DATA, 'heavy_tailed_train.csv')), 'y');
[Xh_test, yh_test] = withoutField(readCsv(fullfile(DATA, 'heavy_tailed_test.csv')), 'y');
bart_machine_default = bartmachine.bartMachine(Xh, yh, 'Seed', 2, 'NumChains', 4);
bart_machine_grid = bartmachine.bartMachine(Xh, yh, 'NumCuts', 100, 'Seed', 2, 'NumChains', 4);
fprintf('%.5f\n%.5f\n', rmseOf(bart_machine_default, Xh_test, yh_test), rmseOf(bart_machine_grid, Xh_test, yh_test));
check(2917, 'rmse', rmseOf(bart_machine_default, Xh_test, yh_test)); check(2933, 'rmse', rmseOf(bart_machine_grid, Xh_test, yh_test));

%%
% Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
% 4% _higher_ with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.
%
% The grid lowered the average RMSE of these 20 data sets by 23%. Many other implementations of BART use such a grid, usually with 100 cuts. It has few
% cuts where the values are dense and many among the extreme values.

%% Extensions of the model
% This section extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses, noise whose variance
% depends on the predictors, a transformed response, quantiles, errors of any shape and counts; and several models can be averaged.

%% A linear part and random intercepts
% The model can have a linear part and random intercepts beside the sum of trees, as stan4bart (Dorie et al. 2022) does with Stan:
% $Y = X_{\mbox{lin}}\beta + b_g + f(\mathbf{x}) + \varepsilon$, with $\beta \sim N(0, \mathbf{I})$ on standardized covariates, $b_g \sim N(0, \tau^2)$
% and a half-Cauchy prior on $\tau$. This prior is new in version 2.4.0. The inverse gamma prior of $\tau^2$ that version 2.3.0 had kept $\tau^2$ too
% large: in simulations with 20 groups its 95% interval held the true value in about 78% of the data sets, now in 92 to 97%. With many small groups that
% differ little $\tau^2$ mixes slowly, so look at its effective sample size (|bartMachineConvergenceDiagnostics| reports it) before you use its
% interval.
%
% Each iteration adds conjugate Gibbs steps after the trees, so no Stan is needed. The columns named in |'LinearCovariates'| and |'RandomIntercepts'|
% are then not predictors of the trees, which keeps $\beta$ identified. Predictions, credible and prediction intervals include both parts; a group that
% is not in the training data gets the intercept 0, and its prediction interval the extra variance $\tau^2$. Here |x1| is linear and |g| has eight
% groups (300 rows drawn by R with |set.seed(1)|; |getLinearPart| gives the draws of both parts):

[X_clinics, y_clinics] = withoutField(readCsv(fullfile(DATA, 'random_intercepts.csv')), 'y');
mixed = bartmachine.bartMachineExtended(X_clinics, y_clinics, 'LinearCovariates', {'x1'}, 'RandomIntercepts', 'g', 'Seed', 1, 'NumChains', 1);
linearPart = getLinearPart(mixed);
slope = quantile7(linearPart.beta, [0.025 0.5 0.975]);
fprintf('%.6f ', slope); fprintf('\n');
check(2970, 'beta', slope);

%%

groups = readCsv(fullfile(DATA, 'random_intercepts_groups.csv'));
withTruth = corrcoef(groups.intercept, mean(linearPart.random_intercepts, 1)');
fprintf('%.3f\n', withTruth(1, 2));
check(2987, 'correlation', withTruth(1, 2));

%%
% The true slope is 3, and the second number is the correlation of the estimated with the true intercepts. The same works for classification, where the
% linear part is on the probit scale and the latent variables of the probit model carry it.

%% Censored responses
% For an accelerated failure time model, give the logarithms of the survival or censoring times as the response and the right-censored rows in
% |'Censored'|; |'YUpper'| instead gives interval censoring. In every iteration the sampler draws each censored response from its normal distribution
% truncated to the interval in which it is known to lie, before the trees are updated, as classification draws its latent variables. Predictions are of
% the uncensored response. Ignoring the censoring biases the fit downward (35% of the 400 rows here are censored; the true values are 1.2, 2.0 and 2.8):

timesData = readCsv(fullfile(DATA, 'censored.csv'));
X_times = rmfield(timesData, {'y', 'censored'});
aft = bartmachine.bartMachineExtended(X_times, timesData.y, 'Censored', timesData.censored == 1, 'Seed', 2, 'NumChains', 1);
naive = bartmachine.bartMachine(X_times, timesData.y, 'Seed', 2, 'NumChains', 1);
threeRows = struct('x1', [0.1; 0.5; 0.9], 'x2', [0.5; 0.5; 0.5]);
ofAft = predict(aft, threeRows);
ofNaive = predict(naive, threeRows);
fprintf('aft   %.2f %.2f %.2f\n', ofAft.mean);
fprintf('naive %.2f %.2f %.2f\n', ofNaive);
check(3010, 'table', [ofAft.mean(:); ofNaive(:)]);

%%
% |bartMachineAftSurvival| gives the survival curves of such a model with the summaries of _Survival times_. In every posterior draw the log-time is
% normal with the draw's mean $f(\mathbf{x})$ and standard deviation $\sigma$, so $S(t \mid \mathbf{x})$ is the mean over the draws of
% $1 - \Phi((\log t - f(\mathbf{x}))/\sigma)$, the median survival time of a draw is $\exp(f(\mathbf{x}))$, and the restricted mean survival time is the
% area under $S$ (computed by the trapezoid rule on the given times). The probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:

aftCurves = bartMachineAftSurvival(aft, threeRows, [5 10 20 40]);
fprintf('%.3f %.3f %.3f %.3f\n', aftCurves.survival_mean);   % times x rows: a line per row
check(3042, 'survival', aftCurves.survival_mean);

%%
% and the median survival times with their intervals:

medians = [aftCurves.median_estimate(:), aftCurves.median_lower(:), aftCurves.median_upper(:)]';
fprintf('%9.6f %9.6f %9.6f\n', medians);
check(3052, 'median', medians);

%%
% The true median survival times are $\exp(1.2) = 3.3$, $\exp(2) = 7.4$ and $\exp(2.8) = 16.4$.
%
% For survival times, _Survival times_ below models the hazard in discrete time instead.

%% Heteroskedastic BART
% With |'Heteroskedastic', true| the noise variance depends on $\mathbf{x}$: $s^2(\mathbf{x})$ is the prior estimate of $\sigma^2$ times the product of
% the leaf values of a second forest of |'NumVarianceTrees'| trees (50) with inverse gamma leaves (Pratola et al. 2020), whose prior is that of the
% variance forest of stochtree. The mean forest's leaf updates and Metropolis-Hastings ratios then weight each row by $1/s^2(\mathbf{x})$, and the
% variance forest is updated in the same iteration from the squared residuals, on the logarithmic scale. |'VariancePriorSd'| sets how much the noise may
% vary a priori. Prediction intervals use the $s^2(\mathbf{x})$ of each row, and |bartMachineGetSdPosterior| gives the posterior of $s(\mathbf{x})$. The
% mean of its draws at three new rows:

[X_noisy, y_noisy] = withoutField(readCsv(fullfile(DATA, 'heteroskedastic.csv')), 'y');
noisyModel = bartmachine.bartMachineExtended(X_noisy, y_noisy, 'Heteroskedastic', true, 'Seed', 4, 'NumChains', 1);
noisyRows = struct('x1', [0.5; 0.5; 0.5], 'x2', [0.1; 0.5; 0.9]);
sdHat = mean(bartMachineGetSdPosterior(noisyModel, noisyRows), 2);
fprintf('%.2f ', sdHat); fprintf('\n');
check(3082, 'sd', sdHat);

%%
% and the prediction intervals there:

ofNoisy = predict(noisyModel, noisyRows);
noisyIntervals = [ofNoisy.prediction_lower(:), ofNoisy.prediction_upper(:)]';
fprintf('%.2f %.2f\n', noisyIntervals);
check(3095, 'pi', noisyIntervals);

%%
% The true standard deviations are 0.2, 0.6 and 1.0. The printed summary of such a model gives the smallest, the largest and the median of these
% estimates over the training rows in place of an average $\sigma^2$; the noise of any row is what |bartMachineGetSdPosterior| gives.
%
% When the noise grows with a predictor, a model with one $\sigma^2$ is wrong in two ways. Its prediction intervals have one width everywhere, too wide
% where the noise is small and too narrow where it is large; and the noisiest rows pull its estimate of the mean as hard as the quietest ones. Here the
% mean is linear, $5x_1 + 3x_2$, and the standard deviation is $0.05 + 2.5x_1^2$, growing with $x_1$; $x_3$ is noise:

growing = readCsv(fullfile(DATA, 'growing_noise_train.csv'));
growingTest = readCsv(fullfile(DATA, 'growing_noise_test.csv'));
X_growing = rmfield(growing, {'y', 'y_flat', 'y_mult'});
X_growingTest = rmfield(growingTest, 'y');
plain = bartmachine.bartMachine(X_growing, growing.y, 'Seed', 6, 'NumChains', 1);
het = bartmachine.bartMachineExtended(X_growing, growing.y, 'Heteroskedastic', true, 'Seed', 6, 'NumChains', 1);

%%
% The residual plot of the model with one $\sigma^2$ shows the problem at once: the residuals fan out as the fitted values grow, which they would not if
% the noise had one variance.

checkAssumptionHomoskedasticity(plain, X_growing, 'Tests', {'white'});

%%
% The spread of the residuals grows with the fitted values, the sign that |'Heteroskedastic', true| is needed. On new data, the heteroskedastic model
% estimates the mean better, since it weights each row by $1/s^2(\mathbf{x})$ (the error is that of the posterior mean against the true mean, which a
% simulation knows):

errorOfMean = @(yHat) sqrt(mean((5 * growingTest.x1 + 3 * growingTest.x2 - yHat(:)) .^ 2));
hetTest = predict(het, X_growingTest);
meanErrors = [errorOfMean(predict(plain, X_growingTest)), errorOfMean(hetTest.mean)];
fprintf('plain %.3f, heteroskedastic %.3f\n', meanErrors);
check(3157, 'errors', meanErrors);

%%
% and its 95% prediction intervals hold near 95% of new responses wherever they are, while those of the model with one $\sigma^2$ hold all of them where
% the noise is low and 0.711 where it is high (the three groups of new rows have the lowest, the middle and the highest third of the standard
% deviations):

noise = 0.05 + 2.5 * growingTest.x1 .^ 2;
cuts = quantile7(noise, [1/3 2/3]);
third = 1 + (noise > cuts(1)) + (noise > cuts(2));   % 1 low, 2 middle, 3 high noise
plainEnds = calcPredictionIntervals(plain, X_growingTest);
insidePlain = plainEnds(:, 1) <= growingTest.y & growingTest.y <= plainEnds(:, 2);
insideHet = hetTest.prediction_lower(:) <= growingTest.y & growingTest.y <= hetTest.prediction_upper(:);
coverages = [accumarray(third, insidePlain, [3 1], @mean), accumarray(third, insideHet, [3 1], @mean)];
fprintf('                  low middle  high\nplain           %5.3f  %5.3f %5.3f\nheteroskedastic %5.3f  %5.3f %5.3f\n', coverages);
check(3172, 'coverage', coverages);

%%
% *The tests on these data.* The three tests of |checkAssumptionHomoskedasticity| are described, with their error rates, in _Constant variance_. On
% the data of the example, all three reject constant variance, the BART test with the smallest $p$-value that 50 permutations allow:

fanTests = checkAssumptionHomoskedasticity(plain, X_growing, 'Seed', 6, 'Plot', false);
t = fanTests.Table;
disp(t);
check(3195, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%%
% and with the same predictors and constant noise none does:

plainFlat = bartmachine.bartMachine(X_growing, growing.y_flat, 'Seed', 6, 'NumChains', 1);
flatTests = checkAssumptionHomoskedasticity(plainFlat, X_growing, 'Seed', 6, 'Plot', false);
t = flatTests.Table;
disp(t);
check(3209, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%% Transforming the response
% For a positive, right-skewed response whose spread grows with its mean there is a second remedy besides the variance forest: a model of $\log y$. If
% the effects and the noise are multiplicative, $y = \exp(f(\mathbf{x}) + \varepsilon)$ with $\varepsilon \sim N(0, \sigma^2)$, the logarithm makes the
% noise constant and often the mean simpler, which the variance forest cannot do. With |'ResponseTransform', 'log'| the model is fitted to $\log y$ and
% predicts on the scale of $y$:

logFit = bartmachine.bartMachineExtended(X_growing, growing.y_mult, 'ResponseTransform', 'log', 'Seed', 8, 'NumChains', 1);
ofLogFit = predict(logFit, X_growingTest);   % mean, and the ends prediction_lower and prediction_upper

%%
% |predict| gives the conditional mean of $y$, which is $\exp(f(\mathbf{x}) + \sigma^2 / 2)$, averaged over the posterior draws; the exponential of a
% prediction of $\log y$ would only estimate the conditional median. |bartmachine.kFoldCv| takes the same option, and its errors are on the scale of $y$
% too. With |'Heteroskedastic', true| as well, use |'SummarizePosteriorVia', 'median'| in both functions (since version 2.4.0; |'mode'| is the third
% choice): the posterior mean of $\exp(f(\mathbf{x}) + s^2(\mathbf{x}) / 2)$ does not exist then, as the posterior of $s^2(\mathbf{x})$ has a heavy
% tail, and a few extreme draws can make their average far too large. A warning says at how many rows they do, as does |unreliable_means| in the
% results.
%
% Two simulations compare the three models. Where the effects are multiplicative ($y = \exp(0.7u(\mathbf{x}) + \varepsilon)$), the model of $\log y$ had
% the smallest error in all 20 data sets: an RMSE of the mean of 0.308, against 0.538 of the heteroskedastic model and 0.561 of that with one
% $\sigma^2$. Where the mean is additive on the scale of $y$, it had a larger error than the heteroskedastic model in all 20: 1.582, against 1.156, and
% 1.248 with one $\sigma^2$. The 90% prediction intervals of all three covered 89 to 90% of new responses. These are means over 20 data sets with 1,000
% rows and 1,000 test rows, default settings and one chain, run in R on the same engine.
%
% The tests of constant variance cannot tell the two cases apart: Breusch-Pagan and White rejected for the model with one $\sigma^2$ in all 40 data
% sets. Therefore try |'Heteroskedastic', true| first, since it keeps the scale of $y$; for a positive, right-skewed response fit the model of $\log y$
% too, and keep the one that predicts better out of sample, with both errors on the scale of $y$. For a response with zeros, _Responses with many zeros_
% has a model of its own. With a model of $\log y$, variable importance, interactions and covariate tests are about $\log y$.

%% Quantiles, errors of any shape and counts
% The models so far describe the mean of a continuous response with normal noise. Three options, in MATLAB since version 2.4.0, replace this part of the
% model and keep the trees.

%% Quantiles
% With |'Quantile', p| the trees model the $p$ quantile of the response instead of its mean (Kindo et al. 2016). The errors then have an asymmetric
% Laplace distribution whose $p$ quantile is 0, which makes the fit minimize the check loss of quantile regression, and which is a mixture of normals
% (Kozumi and Kobayashi 2011), so that the trees are updated as usual. Here the noise is skewed and its spread grows with |x1|:
% $y = 4x_1 + (0.5 + x_1)E$ with $E$ exponential (500 rows drawn by R with |set.seed(11)|). The 0.05 and the 0.95 quantile at three new rows, each
% beside the true one:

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
check(3287, 'table', quantiles);

%%
% The two predictions are the ends of a 90% interval for a new response. We check it on 5,000 new rows, by the shares of the responses below the lower
% and above the upper one:

beyond = [mean(fresh.y_skew < meanOf(q05, X_fresh)), mean(fresh.y_skew > meanOf(q95, X_fresh))];
fprintf('below %.3f, above %.3f\n', beyond);
check(3311, 'beyond', beyond);

%%
% About 8.7% of the responses are below the lower end and 7.9% above the upper one instead of 5%, so the interval contains 83% of them, not 90%. With
% 500 rows, two quantiles this far out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond
% it, here the upper one, is uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a
% device and not a model of the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise (|calibration/quantile_bart/| in the
% repository) the 95% intervals of the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so
% their predictions can cross. |bartmachine.kFoldCv| reports the check loss, by which settings can be compared; the default of $k$ is 5 for these
% models.

%% Errors of any shape
% If the shape of the noise is unknown but the same for all rows, |'NonparametricErrors', true| estimates it along with the trees, as a
% Dirichlet-process mixture of normals (George et al. 2019). The noise may then be skewed, heavy-tailed or have several modes. |getErrorDensity| gives
% the estimated density, for errors whose mean is 0. In this example the errors are exponential; the table has the true density at five errors, its
% estimate and a 95% credible interval:

anyShape = bartmachine.bartMachineExtended(X_skew, skewed.y_exp, 'NonparametricErrors', true, 'Seed', 12, 'NumChains', 1);
errorsAt = [-1.5; -0.75; 0; 1; 3];
density = getErrorDensity(anyShape, 'Grid', errorsAt);
shape = [errorsAt, (errorsAt >= -1) .* exp(-(errorsAt + 1)), density.density(:), density.intervals]';
fprintf(' error truth estimate ci_lower ci_upper\n');
fprintf('%6.2f %5.3f %8.3f %8.3f %8.3f\n', shape);
check(3337, 'table', shape);

%%
% We compare the prediction intervals with those of a model with normal errors, on 5,000 new rows: the shares of the responses below and above the
% intervals:

normalErrors = bartmachine.bartMachine(X_skew, skewed.y_exp, 'Seed', 12, 'NumChains', 1);
ofShape = predict(anyShape, X_fresh);
normalEnds = calcPredictionIntervals(normalErrors, X_fresh);
misses = [mean(fresh.y_exp < ofShape.prediction_lower(:)), mean(fresh.y_exp > ofShape.prediction_upper(:)), ...
          mean(fresh.y_exp < normalEnds(:, 1)), mean(fresh.y_exp > normalEnds(:, 2))];
fprintf('           below above\nany shape  %.3f %.3f\nnormal     %.3f %.3f\n', misses);
check(3355, 'misses', misses);

%%
% The estimate follows the skewed density, smoothed where the true one jumps from 0 to its peak at $-1$. The 95% prediction intervals of both models
% contain about 95 to 97% of new responses, but those of the model with normal errors miss on one side only: they reach down to values that never occur
% and are too short above. Prediction intervals are the quantiles of the mixture. If the noise also changes with the predictors, use |'Quantile', p| or
% |'Heteroskedastic', true| instead: the options cannot be combined.

%% Counts
% |bartmachine.bartMachineCount| fits counts with log-linear trees (Murray 2021): the logarithm of the rate is a sum of trees. The counts are Poisson,
% or with |'Family', 'negative_binomial'| vary more, with variance $\mu + \mu^2 / \kappa$ for the mean $\mu$ and a $\kappa$ drawn with the trees. If the
% counts were made over different times or populations, give these as |'Exposure'|. Here 500 counts of visits over 1 to 5 hours have the rate
% $\exp(1 + x_1)$ per hour and $\kappa = 2$; the predictions are for 1, 1 and 4 hours:

visits = readCsv(fullfile(DATA, 'visits.csv'));
visitModel = bartmachine.bartMachineCount(rmfield(visits, {'hours', 'visits'}), visits.visits, 'Family', 'negative_binomial', 'Exposure', visits.hours, ...
                                          'Seed', 13, 'NumChains', 1);
expected = predict(visitModel, threeRows, 'Exposure', [1; 1; 4]);
counts = [[1; 1; 4] .* exp(1 + threeRows.x1), expected.mean(:), expected.lower(:), expected.upper(:), expected.pi_lower(:), expected.pi_upper(:), ...
          expected.prob_zero(:)]';
fprintf(' truth  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero\n');
fprintf('%6.2f %6.2f %8.2f %8.2f %8d %8d %9.2f\n', counts);
check(3384, 'table', counts);

%%

kappa = quantile7(getfield(summaryValues(visitModel), 'dispersion'), [0.025 0.5 0.975]);
fprintf('%.2f ', kappa); fprintf('\n');
check(3400, 'kappa', kappa);

%%
% |y_hat| is the expected count at the given exposure, with its credible interval; |pi_lower| and |pi_upper| are the ends of the prediction interval of
% a new count, and |prob_zero| is the probability of a zero. The last line has the 0.025, 0.5 and 0.975 quantiles of the draws of $\kappa$.
% _Calibration_ above shows how to find out whether a Poisson model is enough. The same log-linear trees are a method for more than two classes too
% (|logit|, in _More than two classes_).

%% Averaging several models
% The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
% several models averages over such modes. R's |bartMachineArr| builds 9 more models with the settings of a model, whose seeds it derives from the
% model's seed, and |predict_bartMachineArr| averages the predictions of the 10. |bartmachine.bartMachineArr| builds all 10 from the data and the
% options, the first being the model of |bartmachine.bartMachine|, and |bartmachine.predictBartMachineArr| averages the predictions as R does. On the
% Friedman data with 10 covariates and the 1,000 test observations of _Interaction constraints_:

[Xarr, yarr] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
[Xarr_test, yarr_test] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_test.csv')), 'y');
bart_machine_arr = bartmachine.bartMachineArr(Xarr, yarr, 10, 'Seed', 1, 'NumChains', 4);   % R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = bartmachine.predictBartMachineArr(bart_machine_arr, Xarr_test);
rmseArr = sqrt(mean((y_hat_arr - yarr_test) .^ 2));
fprintf('%.6f\n', rmseArr);
check(3427, 'rmse', rmseArr);

%%
% The RMSE is lower than the 1.218 of the single model, at ten times the cost.

%% Saving and reproducing
% This section saves a model and reads it back, also in another language, and gets the same results again.

%% Model persistence across sessions and languages
% A model is written to a file (|bartMachineSave(model, path)|), or turned into bytes (|toBytes|, read back by |bartmachine.fromBytes|), in the engine's
% own format, which the packages for every language read alike: R reads it with |bart_machine_load()|, and a model built here predicts the same in R,
% Python or Julia. For the same data, options and seed every language writes the same bytes. The training data are not in the file, nor the labels of
% the two classes of a classification model (give them to |bartmachine.bartMachineLoad|). In MATLAB a model can also be stored in a MAT-file with the
% built-in |save|, which keeps the labels of the classes.

bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumChains', 4);   % R's bartMachine(X, y, seed = 1), on the Friedman data above
modelFile = [tempname() '.bart'];
bartMachineSave(bart_machine, modelFile);                          % R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = bartmachine.bartMachineLoad(modelFile);                              % R's bart_machine_load, in this or any other language
yHat = predict(loaded, rowsOf(X, 1:4));
fileInfo = dir(modelFile);
sameBits = isequal(yHat, predict(bart_machine, rowsOf(X, 1:4)));
fprintf('%.6f ', yHat); fprintf('\n%.5f %d\n', fileInfo.bytes / 1e6, sameBits);
check(3465, 'y_hat', yHat'); check(3542, 'size', fileInfo.bytes / 1e6); check(3542, 'same', double(sameBits));

%%
% The training data are the Friedman data above ($n = 500$, $p = 10$); the file is that of R, byte for byte, and its size is R's. A loaded model
% predicts and gives intervals, and has its draws of $\sigma^2$ and its trees; what it does not have is the record of its sampler (the burn-in and the
% acceptance of the proposals), which |plotConvergenceDiagnostics| needs. The functions that build many models (|bartmachine.kFoldCv|,
% |bartmachine.covImportanceTest| and the others) take the data and the options, not a model.

%% Backwards compatibility
% Models of R's package from before version 2.0 were Java objects, which no current version can read. They can be converted without fitting them again.
% Export the model in version 1.4.5 of R's package, the last one with the Java engine. Then import the file in the current version for R, and save it as
% a model file, which |bartMachineLoad| reads here:
%
%   # in an R library with bartMachine 1.4.5 (needs Java)
%   bart_machine <- readRDS("old_model.rds")
%   bart_machine_export(bart_machine, "portable.rds")
%   
%   # in the current bartMachine for R (no Java)
%   bart_machine_save(bart_machine_import("portable.rds"), "old_model.bart")
%
% For a regression and a classification model with a factor and missing values, the predictions, probabilities and credible intervals after the
% conversion were exactly those of version 1.4.5. The model must have been built with |serialize = TRUE|; otherwise its trees were never in the saved
% file, and it has to be rebuilt. Version 1.4.5 also reads the models saved by versions 1.3.4 to 1.4.4. It needs Java 21 or later, and is on GitHub, not
% on CRAN: |remotes::install_github("kapelner/bartMachine", ref = "v1.4.5", subdir = "bartMachine")|.

%% Reproducibility
% The |'Seed'| makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
% from the seed, so that with |'NumChains'| a seeded model is the same for any number of threads, and on every platform:

bm4 = bartmachine.bartMachine(X, y, 'NumChains', 4, 'Seed', 1, 'NumThreads', 4);
bm1 = bartmachine.bartMachine(X, y, 'NumChains', 4, 'Seed', 1, 'NumThreads', 1);
same = isequal(predict(bm4, X), predict(bm1, X));
disp(same)
check(3626, 'same', same);

%%
% The seed also decides every random step of the functions that use it: the folds of |bartmachine.kFoldCv|, the permutations of
% |bartmachine.covImportanceTest| and |bartmachine.varSelectionByPermute|, and the models of |bartmachine.investigateVarImportance| and
% |bartmachine.interactionInvestigator|. Calling one of them twice gives the same result; to see how much a result varies, use another seed. Without a
% seed, models differ from run to run.
%
% Without a number of chains a model has a chain per thread, so a seeded result is then reproducible for a given number of threads but differs between
% numbers of threads. Results for a given seed can differ between versions, as some changed how random numbers are drawn; since version 2.2.0 a model
% with a given seed is the same on every platform.

%% Features for classification
% The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
% pressure and glucose concentration, and no missing values. They are |Pima.te| of the R package MASS, which is under the GPL, so they are not in the
% repository: |loadPima| downloads them from the Rdatasets collection the first time, and checks by their SHA-256 that they are the data of R's
% vignette:

[X, y] = withoutField(loadPima(DATA), 'type');
fprintf('%d No, %d Yes\n', sum(strcmp(y, 'No')), sum(strcmp(y, 'Yes')));

%%
% A model for classification has the same settings except $q$ and $\nu$, as there is no $\sigma^2$. A response of two classes makes a classification
% model; it predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor. The toolbox's target
% is the second label in sorted order unless |'PositiveClass'| says otherwise, so we give |'PositiveClass', 'No'|. For classification, R's
% |bartMachineCV| chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted probability and the 0/1
% outcome), over $m \in \{50, 200\}$. Since bartMachine 2.3.0 a model for classification draws $k$ (|'SampleK'|); its draws are more autocorrelated, so
% such a model keeps 1,500 posterior samples by default instead of 1,000, about as many effective draws as 1,000 with a fixed $k$. As $k$ is sampled, R
% tries only $k = 2$, the start of every chain; the models of the folds have four chains here. |cvModelClassification| does this with
% |bartmachine.kFoldCv| and |bartmachine.bartMachine|:

[bart_machine_cv, best, cvStats] = cvModelClassification(X, y, 'No');
fprintf('the winner: k = %g, m = %d\n', best.K, best.NumTrees);
check(3678, 'k', best.K); check(3678, 'num_trees', best.NumTrees);

%%
% R's summary of a classification model gives the largest split $\hat{R}$ of $f(x)$ at 50 training rows and the confusion matrix of the training data,
% with the error rates of the rows and of the columns:

showSummary(bart_machine_cv, 3689);

%%
% The out-of-fold Brier score of each grid point, from the lowest:

fprintf('k = %.1f, m = %3d: %.4f\n', cvStats');
check(3718, 'table', reshape(cvStats', 1, []));

%%
% With $k$ drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little. A numeric response is a
% regression unless |'Classification', true| is given; cellstr, string, categorical and logical responses are classes.
%
% The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
% predicts more "Yes" (|'ProbRuleClass'| of |predictClass|, R's |prob_rule_class|). As R's vignette, we do so with a model of the default settings
% (|bartMachine(X, y, prob_rule_class = 0.7, seed = 1)|); the threshold does not change the model, only its labels:

bart_machine_07 = bartmachine.bartMachine(X, y, 'PositiveClass', 'No', 'Seed', 1, 'NumThreads', 4);
showSummary(bart_machine_07, 3758, 0.7);

%%
% This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
% problem. Out-of-sample statistics, from 10-fold cross-validation:

cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 4, 'PositiveClass', 'No');
pNo = cv.Predictions(:, 1);
oos = bartmachine.classificationErrors(strcmp(y, 'No'), pNo);   % the counts, Brier score and log loss, by the engine as R's
confusion = confusionTable(oos.counts, {'No', 'Yes'});
brier = oos.brier_score;
logLoss = oos.log_loss;
fprintf('\nbrier_score %.7f, log_loss %.7f\n', brier, logLoss);
check(3790, 'table', reshape(confusion', 1, [])); check(3800, 'brier_score', brier); check(3800, 'log_loss', logLoss);

%%
% Probabilities of "No" and class labels:

prob = predict(bart_machine_cv, rowsOf(X, 1:2));
labels = predictClass(bart_machine_cv, rowsOf(X, 1:2));
fprintf('%.3f %.3f\n', prob);
fprintf('%s %s\n', labels{:});
check(3821, 'prob', prob); check(3827, 'labels', labels);

%%
% In the permutation tests of _Does a variable matter?_, the share of misclassified rows takes the place of the pseudo-$R^2$, and the $p$ value is the
% share of samples, again counting the model itself, with a _lower or equal_ error. For |age|:

ageTest = bartmachine.covImportanceTest(X, y, 'Covariates', 'age', 'PositiveClass', 'No', 'K', best.K, 'NumTrees', best.NumTrees, 'Seed', 1, ...
    'NumChains', 4);
fprintf('p = %.3f\n', ageTest.PValue);
check(3850, 'pval', ageTest.PValue);
bartmachine.plot(ageTest);

%%
% Its effect, controlling for the other predictors, is not significant at the 5% level ($p = 8/101 \approx 0.079$): 7 of the 100 null samples, built
% without the information in |age|, classify at least as well as the model. (R compares the errors after rounding them to three decimals, the toolbox
% without rounding; they agree here.) Partial dependence is on the probit scale of the probability of "No", which falls with glucose roughly linearly:

pdPlot(bart_machine_cv, X, 'glu', unique(quantile7(X.glu, levels)));

%%
% Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

ci = calcCredibleIntervals(bart_machine_cv, rowsOf(X, 1:2));
fprintf('%.3f %.3f\n', ci');
check(3898, 'ci', ci');

%%
% |bartMachineGetPosterior| returns the draws of the probabilities.
%
% Whether the probabilities mean what they say is checked by |checkCalibration| (see _Calibration_ above). For classification it compares the predicted
% probability of the target level with its observed share:

calibration = checkCalibration(bart_machine_cv, X, 'Seed', 1);
disp(calibration)
t = calibration.Table;
check(3917, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));

%%
% |location| compares the number of subjects with "No" with the sum of their probabilities, and |spread| is the test of Spiegelhalter (1986), which is
% positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
% and ordinal models there is a panel, and a pair of tests, for each level.
%
% The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
% follows the dashed line.
%
% *More about these models.* The log loss or the misclassification rate can choose the hyperparameters instead of the Brier score (|'LossFunction'|).
% The misclassification rate ignores how good the predicted probabilities are and, rounded to three decimals, often ties across the grid. With a fixed
% $k$ the grid for $k$ is $\{0.5, 1, 2\}$: a smaller $k$ shrinks the probabilities less toward the middle, and in our benchmarks this grid lowered the
% Brier score on held-out data by up to 16%. Before the threshold was raised, 34.9% of the true "Yes" were predicted as "No"; with 0.7 it is 11.0%.

%% More than two classes
% A response with $K > 2$ classes gives a multiclass model, chosen by |'MulticlassMethod'|. |sequential| fits $K-1$ probit models: in the order of
% |'ClassOrder'| (by default that of the classes), model $k$ is fit to the records of classes $k, \ldots, K$ and gives
% $q_k(\mathbf{x}) = P(Y = k \mid Y \ge k, \mathbf{x})$, so that $P(Y = k \mid \mathbf{x}) = q_k(\mathbf{x}) \prod_{j<k} (1 - q_j(\mathbf{x}))$. The
% models have independent posteriors, so every combination of their draws is a posterior draw of the class probabilities. |probit_independent| (the
% default) is the multinomial probit of Kindo, Wang and Peña (2016) with independent latent utilities $W_k \sim N(G_k(\mathbf{x}), 1)$, one sum of trees
% per class and no reference class, and |probit| the multinomial probit with $K-1$ correlated utilities relative to |'ReferenceClass'| and their
% covariance matrix (whose first diagonal element is 1), drawn from its full conditional in the parameterisation of McCulloch, Polson and Rossi (2000),
% which keeps every step an exact Gibbs step. In every method each forest is updated by an ordinary BART step, so the Gibbs sampler draws from the exact
% posterior. Predictions are a probability per row and class, the posterior draws also have one per draw, and credible intervals two ends per row and
% class.
%
% The example is the |iris| data (Fisher 1936), split by R into 100 training and 50 test rows. The probabilities of the classes setosa, versicolor and
% virginica at three test rows:

[X_iris, species] = withoutField(readCsv(fullfile(DATA, 'iris_train.csv')), 'Species');
[X_irisTest, speciesTest] = withoutField(readCsv(fullfile(DATA, 'iris_test.csv')), 'Species');
mcSequential = bartmachine.bartMachine(X_iris, species, 'MulticlassMethod', 'sequential', 'Seed', 1, 'NumChains', 1);
probabilities = predict(mcSequential, rowsOf(X_irisTest, [1 20 40]));
fprintf('%10s', mcSequential.Classes{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f\n', probabilities');
check(3966, 'probabilities', probabilities');

%%
% and the share of misclassified test rows, the multiclass Brier score and the log loss:

e = bartPredictForTestData(mcSequential, X_irisTest, speciesTest);
fprintf('misclassified %.3f, Brier score %.3f, log loss %.3f\n', e.misclassified, e.brier, e.log_loss);
check(3980, 'errors', [e.misclassified, e.brier, e.log_loss]);

%%
% With |probit_independent| the same split gives misclassification 0.040, Brier score 0.068 and log loss 0.166, and with |probit| 0.040, 0.058 and
% 0.131. The calibration study compares the methods in five simulations and on seven real data sets with 3 to 26 classes. In the simulations they are
% practically equally accurate. On most of the real data one of the two probit methods is the best of the three; |sequential| is on |iris| and
% |wine_red|, by little. The fit of |sequential| also depends on the order of the classes: in the study, reversing the order changed the probabilities
% on average about as much as moving the reference class of |probit| did, by 0.05 at most. |sequential| is the fastest and |probit_independent| the
% slowest, as it has to integrate for the class probabilities; the difference matters most with many classes. The default is nevertheless
% |probit_independent|, which treats all classes alike; |sequential| suits classes with a natural order (such as ordered categories) and large problems
% where time matters, and |probit| a few classes whose alternatives may be correlated.
%
% A fourth method, |logit|, is multinomial logistic regression with log-linear trees (Murray 2021):
% $P(Y = k \mid \mathbf{x}) = f_k(\mathbf{x}) / \sum_l f_l(\mathbf{x})$, with a sum of trees for the logarithm of each $f_k$. It treats all classes
% alike and needs no integration. On the same split:

mcLogit = bartmachine.bartMachine(X_iris, species, 'MulticlassMethod', 'logit', 'Seed', 1, 'NumChains', 1);
e = bartPredictForTestData(mcLogit, X_irisTest, speciesTest);
fprintf('misclassified %.3f, Brier score %.3f, log loss %.3f\n', e.misclassified, e.brier, e.log_loss);
check(4015, 'errors', [e.misclassified, e.brier, e.log_loss]);

%%
% In the calibration study it had a lower log loss than the default on five of the seven real data sets, but was slightly worse in six of seven
% simulations, took longer, and with 26 classes its 95% credible intervals held the true probability only 90% of the time. So consider it when good
% class probabilities matter most, and compare it with the default on your own data.
%
% The functions that tune, test and explain a model work for multiclass models too, all computed in the engine. The cross-validation of hyperparameters
% tries a grid of numbers of trees, $k$ and $\alpha$ by the out-of-fold class probabilities (by default their multiclass Brier score); the covariate
% test compares the in-sample multiclass Brier score of the model with those of models fit with the covariates permuted (one test for all classes); the
% partial dependence is that of every class probability, one panel per class; and the convergence diagnostics report $\hat{R}$ and the effective sample
% size of the number of leaves of every forest and of every class probability at the rows they check.
%
% The grid, with $k$, the number of trees, the Brier score and the log loss, the best setting first:

[~, irisCv] = bartmachine.bartMachineCV(X_iris, species, 'NumTreesCvs', [20 50], 'KCvs', [1 2], 'KFolds', 3, 'Seed', 1, 'NumChains', 1);
irisStats = irisCv.CvStats;
irisStats = [irisStats.k, irisStats.num_trees, irisStats.brier_score, irisStats.log_loss]';
fprintf('k num_trees brier_score log_loss\n');
fprintf('%d %9d %11.3f %8.3f\n', irisStats);
check(4046, 'cv_stats', irisStats);

%%
% The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:

mcDefault = bartmachine.bartMachine(X_iris, species, 'Seed', 1, 'NumChains', 1);
measures = fieldnames(X_iris);   % Sepal.Length, Sepal.Width, Petal.Length, Petal.Width
pd = pdPlot(mcDefault, X_iris, measures{3}, quantile7(X_iris.(measures{3}), [0.1 0.5 0.9]), 'Plot', false);
average = squeeze(mean(pd.Averages, 2));   % values x classes
fprintf('%10s', mcDefault.Classes{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f\n', average');
check(4059, 'pd', average');

%%
% And the $p$-value of the test of the petal width:

widthTest = bartmachine.covImportanceTest(X_iris, species, 'Covariates', measures(4), 'NumPermutations', 20, 'Seed', 1, 'NumChains', 1);
fprintf('%.8f\n', widthTest.PValue);
check(4072, 'p_value', widthTest.PValue);

%%
% All 20 models with the petal width permuted fit the training data worse than the model (the smallest possible p-value with 20 permutations, 1/21).

%% Ordinal responses
% An ordered response with three or more levels gives a cumulative probit model: level $k$ is observed when
% $c_{k-1} < f(\mathbf{x}) + \varepsilon \le c_k$, $\varepsilon \sim N(0, 1)$, with $c_1 = 0$ (the trees carry the location). The latent variables are
% drawn between their cutpoints, and the cutpoints by a random-walk Metropolis step on the logarithms of their gaps with the latent variables integrated
% out (Cowles 1996). The probit link is the default. |'OrdinalLink', 'cloglog'| gives instead the cumulative complementary log-log model,
% $P(y \le k) = 1 - \exp(-\exp(c_k - f(\mathbf{x})))$, as in Alam and Linero (2025): the sampler draws for each row a latent exponential time with rate
% $\lambda(\mathbf{x}) = e^{-f(\mathbf{x})}$ between $e^{c_{k-1}}$ and $e^{c_k}$, and the trees' leaves are the logarithms of gamma-distributed factors
% of $\lambda$, so every step is a conjugate Gibbs or Metropolis step. The link matters mostly for the intervals: on data simulated with one link, the
% 95% intervals of the class probabilities of the model with the other link cover too little, most of all in the outermost levels, and the more so the
% more data there are, while they are conservative with the right link. The log loss barely differs, so it is a poor guide to the link; the error of the
% probabilities differs more, and increasingly with $n$.
%
% |bartmachine.bartMachineOrdinal| fits these models. Here a grade from poor to excellent rises with |x1| (500 rows drawn by R with |set.seed(3)|). The
% probabilities of the four levels at a low and a high |x1|:

[X_grades, grade] = withoutField(readCsv(fullfile(DATA, 'ordinal.csv')), 'y');
gradeLevels = {'poor', 'fair', 'good', 'excellent'};
ordinal = bartmachine.bartMachineOrdinal(X_grades, grade, 'Levels', gradeLevels, 'Seed', 3, 'NumChains', 1);
ofLevels = predict(ordinal, struct('x1', [0.1; 0.9], 'x2', [0.5; 0.5]));
fprintf('%10s', gradeLevels{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f%10.3f\n', ofLevels.class_probs');
check(4111, 'probabilities', ofLevels.class_probs');

%%
% The posterior means of the cutpoints, which |getCutpoints| gives:

cutpoints = mean(getCutpoints(ordinal), 1);
fprintf('%.2f ', cutpoints); fprintf('\n');
check(4126, 'cutpoints', cutpoints);

%% Models built on the fits
% bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
% and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART models to them and summarizes their posterior draws,
% all in the C++ engine, so the same models are in every language: in MATLAB |bartmachine.bartMachineCausal|, |bartMachineSurvival|,
% |bartMachineCompetingRisks|, |bartMachineRecurrent| and |bartMachineHurdle|. Each takes the covariates, its responses, the options of
% |bartmachine.bartMachine| that set the prior and the chains (|'NumTrees'|, |'NumSamples'|, |'Seed'|, ...), with the same defaults (but the sparse
% prior, which is off for causal effects), and options of its own, and gives a |bartmachine.WrapperModel|, whose results are structs with a field per
% name of R. Their files are version 3 of the model file, which R reads too. As above, |'NumChains', 4| stands for R's 4 cores.

%% Causal effects
% The effects are estimated as Hill (2011) proposed: the response surface $f(\mathbf{x}, z)$ is a BART model with the treatment as one more covariate,
% every unit is predicted under treatment and under control, and the differences $f(\mathbf{x}_i, 1) - f(\mathbf{x}_i, 0)$ of the posterior draws are
% draws of the individual effects. Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect
% on the treated (ATT) and on the controls (ATC); they are averages over the units in the data, the conditional average effects of R's bartCause. The
% estimated propensity score as a covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho
% 2020). A binary response is fit by classification (|'Binary'|), and the effects are then differences of probabilities.
%
% A binary treatment $z$ whose effect grows with $x_2$, and a confounder $x_1$ that drives both the treatment and the response (500 rows drawn by R with
% |set.seed(1)|, in |data/causal.csv|). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
% and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
% propensity score is far from those of the other group are flagged (the rule "sd"):

causalData = readCsv(fullfile(DATA, 'causal.csv'));
causal = bartmachine.bartMachineCausal(struct('x1', causalData.x1, 'x2', causalData.x2), causalData.z, causalData.y, 'Seed', 1, 'NumChains', 4);
s = summaryValues(causal);
fprintf('n = %d (%d treated), propensity score as covariate: estimated\n', s.num_units, s.num_treated);
fprintf('overlap rule "sd" flags %d units\n', s.num_flagged);
estimates = [s.estimates, s.num_averaged(:)];   % ATE, ATT, ATC: estimate, sd, lower, upper, n
names = {'ATE', 'ATT', 'ATC'};
for i = 1:3, fprintf('%s %8.3f %8.4f %8.3f %8.3f %4d\n', names{i}, estimates(i, :)); end
check(4171, 'estimates', reshape(estimates', 1, [])); check(4171, 'treated', s.num_treated); check(4171, 'flagged', s.num_flagged);

%%
% The effect of the treatment is $1 + x_2$, whose mean is 1.5. R's |generics::tidy()| gives the estimates as a data frame with more digits;
% |estimates(causal)| gives them as a table (a struct in Octave), here printed with broom's names:

fprintf('%-4s %10s %10s %10s %10s %4s\n', 'term', 'estimate', 'std.error', 'conf.low', 'conf.high', 'n');
for i = 1:3, fprintf('%-4s %10.7g %10.7g %10.7g %10.7g %4d\n', names{i}, estimates(i, :)); end
check(4204, 'tidy', reshape(estimates', 1, []));

%%
% |predict(causal, X)| gives the individual effects at new rows, and |fitResults(causal)| those at the training rows (|cate_mean|, |cate_lower|, ...)
% and their draws (|cate_draws|).
%
% Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
% its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause (|'OverlapRule'|: |'sd'| or |'chisq'|), and are left out
% of the averages with |'ExcludeFlagged', true|.
%
% The sparse prior (see _Informed prior information on covariates_), the default of the other models, is off here (|'Sparse', false|), in the model of
% the response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the
% prior can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at
% their stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is
% large, so set |'Sparse', true| if you expect one of the two. When treatment was more likely for units with a higher expected response, the default
% overestimated absent and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.
%
%   Average effect  Sparse prior            Bias   RMSE  Coverage   Found
%   ---------------------------------------------------------------------
%   0               off (default)  0.025 (0.005)  0.176     96.4%    3.6%
%                   on             0.016 (0.003)  0.112     99.2%    0.8%
%   0.5             off (default) -0.010 (0.005)  0.185     95.1%   72.7%
%                   on            -0.060 (0.006)  0.211     92.4%   51.6%
%   1.5             off (default) -0.019 (0.006)  0.190     95.3%  100.0%
%                   on            -0.014 (0.005)  0.177     95.9%   99.8%
%
% Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
% that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
% engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates (|calibration/causal/small_effects/| in the
% repository).
%
% Since version 2.4.0 there is a middle way for observational studies with many covariates of which few matter: with |'SparseCovariatesOnly'| the sparse
% prior is used for the covariates, while the treatment and the propensity score keep a fixed share of the splits. In simulations with a numeric
% response this lowered the RMSE of the average effect by 5 to 7% with 5 and 20 covariates and by about 20% with 100, at a similar coverage. It gained
% little in randomized trials with few covariates, next to nothing for binary responses, and nothing where half of the covariates matter, so it is off
% by default.
%
% *Checking the assumptions.* An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
% covariates that the adjustment balances, and no unmeasured confounder. |checkCausalAssumptions| looks at the first two, and says for the third, which
% no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average effect
% (ATE), and the observed covariates as benchmarks:

assumptions = checkCausalAssumptions(causal, struct('x1', causalData.x1, 'x2', causalData.x2), 'Seed', 1, 'Plot', false);
b = assumptions.Balance;
fprintf('%9s %12s %19s\n', 'covariate', 'difference', 'weighted_difference');
for i = 1:2, fprintf('%9s %12.9f %19.9f\n', b.covariate{i}, b.difference(i), b.weighted_difference(i)); end
check(4250, 'balance', [b.difference, b.weighted_difference]');

s = assumptions.Sensitivity;
ate = [s.estimate(1), s.lower(1), s.strength_estimate(1), s.strength_interval(1)];   % the first row: ATE
fprintf('\n%8s %8s %17s %17s\n', 'estimate', 'lower', 'strength_estimate', 'strength_interval');
fprintf('%8.7g %8.7g %17.7g %17.7g\n', ate);
check(4259, 'sensitivity', ate);

b = assumptions.Benchmarks;
fprintf('\n%9s %11s %9s %11s\n', 'covariate', 'difference', 'effect', 'bias');
for i = 1:2, fprintf('%9s %11.8f %9.7f %11.8f\n', b.covariate{i}, b.difference(i), b.effect(i), b.bias(i)); end
check(4267, 'benchmarks', [b.difference, b.effect, b.bias]');
plot(assumptions, 'sensitivity');

%%
% The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
% it is. Before weighting, the means of $x_1$ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves
% 0.07, below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much
% its response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
% Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations _and_
% change the response by 0.75 standard deviations for each of its own. The observed $x_1$ has 0.61 and 0.53, so a confounder stronger than the strongest
% observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.
%
% In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
% points are the observed covariates.

%% Bayesian causal forests
% |bartmachine.bartMachineBcf| fits the Bayesian causal forest of Hahn, Murray and Carvalho (2020),
% $Y = \mu(\mathbf{x}, \hat\pi) + b(\mathbf{x})Z + \varepsilon$ for a binary treatment $Z$, in one Gibbs sampler with two forests. The forest of the
% effect $b(\mathbf{x})$ has 50 shallow trees ($\alpha = 0.25$, $\beta = 3$), and its leaf updates weight each row by $Z^2$, so only treated rows inform
% it. The propensity score $\hat\pi$, estimated by a probit bartMachine unless it is given, is a predictor of $\mu$. In R the function for causal
% effects offers it too, as |method = "bcf"|; here it is this function that gives the same results.
%
% On the data of _Causal effects_, $f(\mathbf{x}, 0) = \mu(\mathbf{x})$ and $f(\mathbf{x}, 1) = \mu(\mathbf{x}) + b(\mathbf{x})$, whose second forest
% shrinks the effect toward homogeneity. The averages and the overlap flags are as there:

causalAgain = readCsv(fullfile(DATA, 'causal.csv'));
bcf = bartmachine.bartMachineBcf(rmfield(causalAgain, {'z', 'y'}), causalAgain.z, causalAgain.y, 'Seed', 1, 'NumChains', 4);
disp(bcf);
bcfValues = summaryValues(bcf);
check(4303, 'estimates', [bcfValues.estimates, bcfValues.num_averaged(:)]'); check(4303, 'treated', bcfValues.num_treated);
check(4303, 'flagged', bcfValues.num_flagged);

%%
% The second example has the true propensity scores (500 rows drawn by R with |set.seed(5)|). The 0.025, 0.5 and 0.975 quantiles of the draws of the
% average effect:

bcfData = readCsv(fullfile(DATA, 'bcf.csv'));
forest = bartmachine.bartMachineBcf(rmfield(bcfData, {'propensity', 'z', 'y'}), bcfData.z, bcfData.y, 'Propensity', bcfData.propensity, 'Seed', 5, 'NumChains', 1);
ate = quantile7(getfield(summaryValues(forest), 'ate_draws'), [0.025 0.5 0.975]);
fprintf('%.2f ', ate); fprintf('\n');
check(4335, 'ate', ate);

%%
% |bcfEffects| gives the effects at new rows:

effects = bcfEffects(forest, struct('x1', [0.5; 0.5], 'x2', [0.1; 0.9]), 'Propensity', [0.5; 0.5]);
fprintf('%.2f ', effects.cate_mean); fprintf('\n');
check(4350, 'effects', effects.cate_mean);

%%
% The true average effect over the rows is about 2, and the true effects at the two new rows are 1.2 and 2.8.

%% Survival times
% Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them (|'NumTimePoints'|), form
% a grid $t_1 < \dots < t_K$. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then
% and 0 otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard
% $h(t_j \mid \mathbf{x}) = \Phi(f(t_j, \mathbf{x}))$ without assuming proportional hazards, and every posterior draw of $f$ gives one of the survival
% function $S(t_j \mid \mathbf{x}) = \prod_{l \leq j} (1 - h(t_l \mid \mathbf{x}))$.
%
% The survival times of 227 patients with advanced lung cancer, |lung| of the R package survival, which is under the LGPL, so it is downloaded like
% |Pima.te| (by |loadLung|; its column |ph.ecog| is |ph_ecog| here); as in R, the rows with a missing value in the five columns used are left out, and
% the event is |status == 2|. The model is a discrete-time probit model on a grid of 20 times, with the time as a covariate:

lung = loadLung(DATA);
keep = ~isnan(lung.time) & ~isnan(lung.status) & ~isnan(lung.age) & ~isnan(lung.sex) & ~isnan(lung.ph_ecog);
lungX = struct('age', lung.age(keep), 'sex', lung.sex(keep), 'ph_ecog', lung.ph_ecog(keep));
surv = bartmachine.bartMachineSurvival(lungX, lung.time(keep), double(lung.status(keep) == 2), 'NumTimePoints', 20, 'Seed', 1, 'NumThreads', 4);
curves = predict(surv, struct('age', [62; 62], 'sex', [1; 2], 'ph_ecog', [1; 1]), 'RmstHorizon', 365);
fprintf('%7g', curves.times(1:6)); fprintf('\n');
fprintf('%7.3f%7.3f%7.3f%7.3f%7.3f%7.3f\n', curves.survival_mean(1:6, :));
check(4376, 'times', curves.times(1:6)); check(4376, 'survival', reshape(curves.survival_mean(1:6, :), 1, []));

%%
% The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
% grid:

medianSurvival = [curves.median_estimate, curves.median_lower, curves.median_upper];
disp(medianSurvival)
check(4391, 'median', reshape(medianSurvival', 1, []));

%%
% The restricted mean survival time up to 365 days, the expected days alive in the first year:

rmst = [curves.rmst_mean, curves.rmst_sd, curves.rmst_lower, curves.rmst_upper];
disp(round(10 * rmst) / 10)
check(4399, 'rmst', reshape(rmst', 1, []));

%%
% The hazard ratio of women to men (|bartMachineHazardRatio|) compares the average hazard over all patients as women with that over all patients as men,
% at every time of the grid and over the whole grid (the last row, R's row "average", shown here):

women = lungX; women.sex(:) = 2;
men = lungX; men.sex(:) = 1;
hr = bartMachineHazardRatio(surv, women, men);
average = [hr.mean(end), hr.median(end), hr.lower(end), hr.upper(end)];
disp(average)
check(4418, 'average', average);

%%
% Women die at about two thirds of the rate of men.
%
% *Checking the predictions.* |checkSurvivalPredictions| predicts every patient out of fold and compares with what happened:

survivalCheck = checkSurvivalPredictions(surv, lungX, 'Seed', 1, 'Plot', false);
disp(survivalCheck)
s = survivalCheck.Summary;   % the concordance, the Brier score, that of the Kaplan-Meier curve, and the scaled one
check(4431, 'concordance', [s.estimate(1), s.lower(1), s.upper(1)]); check(4431, 'brier', s.estimate(2:4));
g = survivalCheck.RiskGroups;
check(4431, 'risk_groups', [g.n, g.observed, g.expected, g.statistic, g.p_value]');

%%
% The concordance index (Harrell, Lee and Mark 1996) is the share of the pairs of patients whose order the model predicts, where 0.5 is chance. The
% Brier score, averaged over time and weighted for censoring (Graf et al. 1999), is 5% lower than that of the Kaplan-Meier curve as everyone's
% prediction. So three covariates say something about survival in these data, but not much. The number of deaths is right on the whole, but the model
% may separate the risk groups somewhat too much: fewer deaths than expected at the highest risk and more in the middle, neither significant at 5%. A
% plot shows the predicted curves of the groups with their Kaplan-Meier curves. The function also takes regression models with right-censored times, but
% not competing risks or recurrent events.

%% Competing risks and recurrent events
% Two models for events beyond a single survival time: events of several types, the first of which ends the time at risk, and events that can happen
% again.

%% Competing risks
% The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
% independent and their draws can be paired.
%
% With causes 1, ..., C of the event (and 0 for censoring), a forest per cause $c$ gives the probability of an event of cause $c$ at each time for the
% subjects at risk who had none of the events of causes $1, \ldots, c - 1$ there (as R's |bart_machine_competing_risks|); the cumulative incidence of
% each cause follows (|incidence_mean| of |predict|: a row per grid time, and a column per row of the new data and cause, cause after cause). 400
% subjects with two causes whose hazards grow with $x_1$ and $x_2$ (drawn by R with |set.seed(2)|), at the 5th, 10th and 15th grid times:

risksData = readCsv(fullfile(DATA, 'competing_risks.csv'));
risks = bartmachine.bartMachineCompetingRisks(struct('x1', risksData.x1, 'x2', risksData.x2), risksData.time, risksData.cause, 'NumTimePoints', 15, ...
    'Seed', 1, 'NumChains', 4);
pred = predict(risks, struct('x1', [0.9; 0.1], 'x2', [0.1; 0.9]));
at = [5 10 15];
event1 = pred.incidence_mean(at, 1:2)';   % rows of the new data x grid times
event2 = pred.incidence_mean(at, 3:4)';
fprintf('event_1\n'); disp(round(1000 * event1) / 1000)
fprintf('event_2\n'); disp(round(1000 * event2) / 1000)
check(4470, 'times', pred.times(at)); check(4470, 'event_1', reshape(event1', 1, [])); check(4470, 'event_2', reshape(event2', 1, []));

%% Recurrent events
% Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
% of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
% can depend on the history. Its running sum over the records of a subject is the expected number of events up to that time given the history.
%
% 200 subjects followed for 20 to 60 days, with events whose daily probability grows with $x$ (drawn by R with |set.seed(3)|; the days of the events are
% in |data/recurrent_events.csv|). The model is a probit model of the intensity on the person-days, with the time, the number of earlier events and the
% time since the last as covariates; the expected numbers of events per subject follow:

subjects = readCsv(fullfile(DATA, 'recurrent.csv'));
events = readCsv(fullfile(DATA, 'recurrent_events.csv'));
eventTimes = arrayfun(@(i) events.time(events.subject == i), (1:numel(subjects.x))', 'UniformOutput', false);
recurrent = bartmachine.bartMachineRecurrent(struct('x', subjects.x), eventTimes, subjects.end_time, 'Seed', 1, 'NumChains', 4);
expected = predict(recurrent, struct('x', subjects.x), eventTimes, subjects.end_time);
observed = cellfun(@numel, eventTimes);
recurrentTable = [subjects.x(1:3), subjects.end_time(1:3), observed(1:3), expected.expected_mean(1:3), expected.expected_sd(1:3), ...
    expected.expected_lower(1:3), expected.expected_upper(1:3)];
disp(round(1000 * recurrentTable) / 1000)
check(4507, 'table', reshape(recurrentTable', 1, []));

%% Responses with many zeros
% A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
% neither normal nor of constant variance. A hurdle model (|bartmachine.bartMachineHurdle|) fits two forests, as in the two-part models of Linero et al.
% (2020): probit BART of whether $y > 0$, with probability $p(\mathbf{x})$, and BART regression of $\log y$ (the log scale is the default) on the rows
% with $y > 0$, with mean $\mu(\mathbf{x})$ and error variance $\sigma^2$. Each pair of posterior draws gives a draw of the mean response
% $p(\mathbf{x}) \exp(\mu(\mathbf{x}) + \sigma^2 / 2)$ and one from the posterior predictive distribution, which is zero with probability
% $1 - p(\mathbf{x})$ and log-normal otherwise.
%
% 500 rows whose response is 0 with a probability that falls with $x_1$ (drawn by R with |set.seed(4)|):

hurdleData = readCsv(fullfile(DATA, 'hurdle.csv'));
hurdle = bartmachine.bartMachineHurdle(struct('x1', hurdleData.x1, 'x2', hurdleData.x2), hurdleData.y, 'Seed', 1, 'NumChains', 4);
h = predict(hurdle, struct('x1', [0.1; 0.9], 'x2', [0.5; 0.5]));
hurdleTable = [h.mean, h.lower, h.upper, h.pi_lower, h.pi_upper, h.prob_zero, h.positive_mean];
fprintf('y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean\n');
disp(round(1000 * hurdleTable) / 1000)
check(4541, 'summary', reshape(hurdleTable', 1, []));
fprintf(['y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for ' ...
         'both rows, which have a zero with probability %.3f and %.3f.\n'], h.prob_zero);

%%
% The prediction interval of a new response starts at zero for both rows, which have a zero with probability 0.745 and 0.192.

%% Prior weights, constraints and missing values
% The models add columns after the covariates: |treatment| and |propensity_score|, |time|, or |time|, |num_previous| and |time_since|. A prior vector
% with a weight per column of the covariates gives the added columns weight 1; |'AddedWeights'| sets theirs too. An added column that no group of
% |'InteractionConstraints'| names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the covariates
% and the hazard with time. A group may also name an added column (by its name, or by its number after the covariates), which then belongs to the groups
% that name it only. Missing values in the covariates are handled by the trees as in plain models (Kapelner and Bleich 2015), in the propensity model
% and the person-time records too.
%
% The options of the forests apply to every forest of a model: missing values in the covariates (|'UseMissingData'|, |'MissingIndicators'|), prior
% weights (|'CovPriorVec'|) and interaction constraints, which may name the columns that the model adds (here |propensity_score| and |treatment|). 500
% rows with a constant effect of 1.5, of which a quarter miss $x_2$ (drawn by R with |set.seed(5)|); with the treatment in a group of its own, the
% effect cannot depend on the covariates, and the individual effects are all the same (the last line, their smallest and largest posterior means):

optionsData = readCsv(fullfile(DATA, 'wrapper_options.csv'));
causal = bartmachine.bartMachineCausal(struct('x1', optionsData.x1, 'x2', optionsData.x2), optionsData.z, optionsData.y, 'Seed', 1, 'NumChains', 4, ...
    'UseMissingData', true, 'InteractionConstraints', {{'x1', 'x2', 'propensity_score'}, {'treatment'}});
s = summaryValues(causal);
estimates = [s.estimates, s.num_averaged(:)];
disp(estimates)
check(4584, 'estimates', reshape(estimates', 1, []));
f = fitResults(causal);
fprintf('%.7g %.7g\n', min(f.cate_mean), max(f.cate_mean));
check(4602, 'range', [min(f.cate_mean), max(f.cate_mean)]);

%% Calibration and other packages
% A Bayesian model should be accurate and its intervals should cover at their stated rate. The |calibration| folder of the package's |git| repository
% holds a study that checks both and compares bartMachine with other packages. This section introduces those packages and the design of the study, and
% reports its results for version 2.3.0, together with those of smaller studies of the sampler, the tests and the other models.

%% The packages compared
% The study fits five other general-purpose R packages that implement the model of Chipman, George, and McCulloch (2010):
%
% * BayesTree (Chipman and McCulloch 2016) is the original implementation, by the authors of the method. It does not keep the trees, so the test data must be given when the model is built.
%
% * BART (Sparapani, Spanbauer, and McCulloch 2021) covers continuous, binary, categorical and time-to-event outcomes.
%
% * dbarts (Dorie, Chipman, and McCulloch 2026) has a fast C++ sampler that can be updated from R and so embedded in larger Bayesian models.
%
% * stochtree (Herren et al. 2026) supports supervised learning and causal inference, and can start its chains with the fast "grow-from-root" algorithm of XBART (He, Yalov, and Hahn 2019).
%
% * flexBART (Deshpande et al. 2026) splits on sets of levels of a categorical predictor instead of on dummy variables (Deshpande 2025).
%
% Packages that fit a different model, such as soft trees, are not part of the study. Linear regression and the random forests of randomForest (Liaw and
% Wiener 2002) and ranger (Wright and Ziegler 2017) serve as references from outside BART. The models of _Models built on the fits_ and the additions to
% the sampler are compared with the functions of BART, dbarts and stochtree for the same models and, for causal effects, with bartCause, which builds on
% dbarts, and the causal forests of grf.
%
% Of the other languages for which bartMachine has a package (_Other languages_), we found maintained and released BART packages with an engine of their
% own only in Python. Two of them are compared with bartmachine, the Python package of bartMachine:
%
% * bartz (Petrillo 2024) fits the same model with JAX, which compiles it for the processor or for a GPU. The depth of its trees is limited, by default to 5.
%
% * pymc-bart (Quiroga et al. 2022) makes BART a component of models written in PyMC, with any likelihood. It samples the trees by particle Gibbs.

%% Design
% Every BART package used 200 trees and four chains of 250 burn-in iterations and 250 kept draws. bartMachine was fit twice: at its other defaults,
% which is what a user gets (and which for binary classification keep 1,500 draws instead of 1,000), and with the model that the other packages fit
% (|sparse = FALSE, sample_k = FALSE|). Only the second fit is compared with them, and their priors were set to those of bartMachine wherever an
% argument allows it, so that the comparison is of implementations. (Small differences remain, such as the candidate split values and the smallest leaf
% that BART allows.) The data were:
%
% * *Simulations* with a known $f$: the Friedman function (also with correlated predictors, many noise predictors, noise whose variance changes with a predictor, and heavy-tailed noise), and linear, step and sparse functions, for $n = 250$ and $n = 1{,}000$. There are versions for regression and for balanced and imbalanced classification. bartMachine at its defaults was fit to 100 replicates of each setting, and the other BART packages and the matched bartMachine to the first 10 of them. The other models have simulations of their own (_The other models_).
%
% * *Real data*, by 10-fold cross-validation: 28 data sets of the repository, the 35 regression tasks of OpenML-CTR23 (Fischer et al. 2023) and 57 binary classification tasks of PMLB (Olson et al. 2017). The other BART packages were run on the 28 repository data sets only, on 16 of them for three or five of the ten folds.

%% Results
% Unless another source is named, the numbers of this section are from the runs of December 23, 2026 with a development version of 2.3.0 (commit
% |a5c75b0|) on GitHub's Linux machines with four cores. Two earlier runs (commits |ee7013c| and |ab89ff4|) gave the same regression, multiclass and
% other models' results. Those of |bart_machine_causal| are of December 24 (commit |98d11ae|), with its new default. Every fit of the study keeps 1,000
% draws, except that bartMachine at its defaults keeps 1,500 for two classes, as a user gets. With 1,000, as in the earlier runs, these models were as
% accurate, but had fewer effective draws.
%
% In the tables, "repository" is the 28 data sets of the package's repository, a number in parentheses is a standard error, and the coverage is that of
% 95% intervals, in percent. The "former defaults" are those of version 2.2.0 (|sparse = FALSE, sample_k = FALSE|).

%% Regression
% *Interval coverage.* Prediction intervals cover at their stated rate, in the simulations and on real data, and credible intervals are conservative
% (Table 1; but see the warning about one chain in _Credible intervals and prediction intervals_). The coverage is an average over $\mathbf{x}$.
% When the variance of the noise is not constant, a single $\sigma^2$ cannot be right everywhere: the intervals are too wide where the noise is low and
% too narrow where it is high, although the average looks fine. |heteroskedastic = TRUE| repairs this (Table 10).
%
%                  Sets  Prediction  Prediction  Credible  Credible   Convergence  Convergence  Convergence
%                        Median      Range       Median    Range      R̂            ESS          R̂ ≤ 1.1
%   -------------------------------------------------------------------------------------------------------
%   Regression, simulations
%   assumptions    6     94.8        94.5–97.9   98.7      97.2–99.8  1.04         92           14
%   hold, n = 250
%   assumptions    6     95.1        94.5–95.7   98.9      98.5–99.6  1.16         20           0
%   hold, n =
%   1,000
%   heavy-tailed   2     95.3        95.3–95.3   98.4      98.3–98.6  1.12         45           0
%   noise
%   unequal        1     93.1                    98.5                 1.16         20           0
%   variance, n =
%   1,000
%   – least noisy  1     99.9
%   third
%   – middle       1     95.1
%   noisy third
%   – most noisy   1     84.4
%   third
%   Regression, real data
%   repository     21    94.5        91.4–99.0                        1.06         59           21
%   OpenML-CTR23   35    94.7        89.3–99.3                        1.23         14           6
%   Two classes, simulations
%   balanced       16                            98.5      96.8–99.9  1.02         281          68
%   about 7%       16                            98.3      97.5–99.5  1.03         199          69
%   positives
%   Two classes, real data
%   repository     7                                                  1.19         19           14
%   PMLB           57                                                 1.03         122          42
%
% *Table 1.* Coverage of the 95% prediction intervals of $y$ and credible intervals of $f(\mathbf{x})$ or $P(Y = 1 \mid \mathbf{x})$, in
% percent, and convergence, of bartMachine at its defaults with 200 trees. "Sets" are settings of the simulations, with 100 data sets each, or real data
% sets, with 10 folds each; the median and the range are over them. The thirds are those of the test data by the size of the noise. $\hat{R}$ and ESS
% (effective draws, of 1,000 for regression and 1,500 for two classes) are medians for $f(\mathbf{x})$; the last column is the percentage of fits
% whose largest $\hat{R}$, over $f(\mathbf{x})$, $\sigma^2$ and the number of leaves, is at most 1.1. The standard error of the coverage in one
% setting is at most 0.4 points, and in one real data set at most 2.3.
%
% *Accuracy against other BART packages.* With the same model and matched priors the packages are close (Table 2). In the simulations flexBART was
% slightly but consistently more accurate than bartMachine, and on the median real data set bartMachine was slightly more accurate than each of the
% others. (The 21 sets come from 15 sources; over these, only the difference from BART is clearly more than noise.) The small |cpu| data set, whose
% predictors are heavy-tailed, stands apart: there only BART did worse than bartMachine. Split values from a grid (|num_cuts|, _Split values from a
% grid_) are worth trying on such data. Follow-up experiments (Table 3) point to the prior of the split values, a part of the model that the settings do
% not match. flexBART also allows splits that leave one side without records, which makes its trees effectively smaller; without such splits its
% advantage in the simulations with 10 predictors disappeared. On six of the real data sets, all five packages were about as accurate as bartMachine
% once their split values were spread evenly over the ranks of the data, as bartMachine's are, instead of over the range of the predictor. Neither prior
% is better in general: on six other real sources bartMachine had no clear advantage over flexBART or dbarts. The simulated predictors are uniform, so
% there the two are nearly the same. When we made them skewed, bartMachine's error was 9% below dbarts's if $f$ varied evenly over the ranks of the
% predictors, and 9% above it if $f$ varied evenly over their range.
%
%                                   bartMachine  BayesTree  BART      dbarts    stochtree  flexBART
%   -----------------------------------------------------------------------------------------------
%   RMSE of bartMachine divided by the package's (below 1: bartMachine is better)
%   16 simulations                               1.00       1.01      1.00      1.01       1.03
%   – bartMachine better                         8 of 16    6 of 16   8 of 16   4 of 16    3 of 16
%   21 real data sets                            0.98       0.98      0.99      0.98       0.99
%   – bartMachine better                         15 of 21   19 of 21  14 of 21  15 of 21   15 of 21
%   – cpu data, n = 209                          2.45       0.64      1.32      1.66       1.39
%   Each package
%   Coverage of f, credible         98.4%        98.0%      97.6%     98.0%     98.0%      98.2%
%   Coverage of y, prediction       94.7%        95.0%      94.8%     94.9%     95.0%      95.2%
%   R̂ of σ², simulations            1.22         1.18       1.19      1.20      1.22       1.20
%   R̂ of f(x), simulations          1.20         1.19       1.23      1.20      1.26       1.23
%   Seconds per fit, n = 1,000      0.5          54.5       14.1      1.0       14.6       4.8
%   – bartMachine: % faster                      99%        97%       53%       97%        90%
%   CPU seconds per fit, n = 1,000  1.6          54.5       14.1      3.7       55.7       4.8
%   – bartMachine: % faster                      97%        89%       57%       97%        67%
%   Effective draws per CPU second  8.3          0.2        0.9       3.9       0.2        2.7
%   Peak memory in MB, n = 1,000    44           79         59        127       308        82
%   – bartMachine: % less RAM used               45%        25%       65%       86%        46%
%
% *Table 2.* Regression: bartMachine and five other BART packages with the same model and matched settings (for bartMachine:
% |sparse = FALSE, sample_k = FALSE|). The error ratios are medians over the settings or data sets, and for |cpu| the mean over five folds. RMSE is
% against the true $f$ in the simulations (10 data sets per setting) and out-of-sample on the real data (3 to 10 folds). Coverage, times, effective
% draws of $f(\mathbf{x})$ and memory are medians over the well-specified regression simulations (the last four with $n = 1{,}000$), and $\hat{R}$
% is the median over the fits of all regression simulations; the intervals are at 95%. The chains of BayesTree and BART were run one after another, so
% compare their CPU seconds, which add up all threads. "% faster" and "% less RAM used" are how much less time or memory bartMachine took, in percent of
% the package's.
%
%   RMSE of bartMachine divided by that of        14 simulations  6 real data sets
%   ------------------------------------------------------------------------------
%   flexBART                                      1.038 (0.004)   0.986 (0.006)
%   – without padding of the range                1.007 (0.005)   0.988 (0.004)
%   – splits between the node's data values only  1.001 (0.003)   1.003 (0.004)
%   – predictors replaced by ranks                                0.998 (0.001)
%   dbarts                                                        0.981 (0.008)
%   – predictors replaced by ranks                                1.000 (0.002)
%
% *Table 3.* Follow-up experiments on the split values: geometric means of RMSE ratios over the regression simulations with 10 predictors (10 new data
% sets each) and over six real data sets without |cpu| (two repeats of five-fold cross-validation), with standard errors over settings or data sets.
%
% *The defaults and other methods.* At its own defaults bartMachine is more accurate than Table 2 shows, because the sparse prior (_Informed prior
% information on covariates_) ignores useless predictors: it beat the former defaults in every simulation, by most with 300 predictors (Table 4). (BART
% offers a sparse prior too; it was not run.) It beat random forests in every simulation and on most of the OpenML-CTR23 tasks, but was only level with
% randomForest on the repository data. It lost to randomForest by most on |forest_fires|, whose response is skewed and about half zeros, and on
% |treemodel_high_p|, with as many predictors as records. Where $f$ is linear, least squares is far better and should be used. The built-in handling of
% missing values is about as good as mean imputation or better, and best where large responses made values more likely to be missing (_Incorporating
% missing data_).
%
%                           Data                         Sets  Median  Smallest  Largest  Below 1
%   ----------------------------------------------------------------------------------------------
%   bartMachine at its defaults, divided by
%   randomForest            simulations                  16    0.40    0.21      0.88     16 of 16
%                           OpenML-CTR23                 35    0.91    0.16      1.34     25 of 35
%                           repository                   21    1.00    0.57      1.30     10 of 21
%   ranger                  simulations                  16    0.40    0.13      0.88     16 of 16
%                           OpenML-CTR23                 35    0.88    0.10      1.41     25 of 35
%                           repository                   21    0.97    0.25      1.09     14 of 21
%   least squares           simulations, nonlinear f     13    0.26    0.09      0.42     13 of 13
%                           simulations, linear f        2     2.77    2.19      3.35     0 of 2
%                           OpenML-CTR23                 35    0.71    0.06      1.54     31 of 35
%                           repository                   19    0.76    0.22      0.95     19 of 19
%   former defaults         simulations, 10 predictors   14    0.90    0.80      0.93     14 of 14
%                           simulations, 300 predictors  2     0.47    0.38      0.55     2 of 2
%   former defaults, tuned  simulations                  16    0.98    0.38      1.25     10 of 16
%   Former defaults tuned by bartMachineCV, divided by the same untuned
%                           simulations                  16    0.93    0.68      1.02     13 of 16
%                           repository                   21    1.00    0.96      1.19     7 of 21
%   Built-in handling of missing values, divided by mean imputation
%                           repository                   9     0.98    0.91      1.02     6 of 9
%
% *Table 4.* Regression: ratios of RMSEs (below 1: the first is better). The ratio of a simulated setting or a real data set is the mean over its data
% sets or folds; the table shows the median, the smallest and the largest of these ratios, and in how many settings or data sets it was below 1.
% Simulations: 100 data sets per setting against random forests and least squares, 10 against the former defaults.

%% Classification
% *Two classes.* The intervals of the probabilities are conservative in balanced and in imbalanced problems (Table 1). With the same model and matched
% settings the BART packages are as close as in regression (Table 5), although on the |ionosphere| data bartMachine had the highest Brier score of the
% six packages; it is the largest ratio of the repository data for each of them. At its defaults bartMachine beat the probability forest of ranger in
% every simulation and on most real data sets. On two PMLB tasks it was no better than predicting the share of each class. The new defaults had a lower
% Brier score than the former ones on |ionosphere| and the four letter recognition tasks of the repository, and a higher one on |breastcancer| and
% |pima_tr2|, by differences within the noise. In the simulations they made little difference; the largest gains came with few useful predictors and
% balanced classes.
%
%                           Data                     Sets  Median  Smallest  Largest  Below 1
%   ------------------------------------------------------------------------------------------
%   bartMachine with the model of the other packages, divided by
%   BayesTree               simulations              32    1.00    1.00      1.00     15 of 32
%                           repository               7     1.00    0.98      1.11     4 of 7
%   BART                    simulations              32    1.00    1.00      1.01     14 of 32
%                           repository               7     1.00    0.96      1.08     5 of 7
%   dbarts                  simulations              32    1.00    1.00      1.00     20 of 32
%                           repository               7     0.99    0.98      1.11     6 of 7
%   stochtree               simulations              32    1.00    0.98      1.00     16 of 32
%                           repository               7     0.97    0.95      1.09     4 of 7
%   flexBART                simulations              32    1.00    0.99      1.01     19 of 32
%                           repository               7     0.99    0.97      1.09     4 of 7
%   bartMachine at its defaults, divided by
%   ranger                  simulations, balanced    16    0.94    0.75      0.98     16 of 16
%                           simulations, imbalanced  16    0.95    0.89      0.98     16 of 16
%                           PMLB                     57    0.93    0.00      1.31     50 of 57
%                           repository               7     0.91    0.76      1.09     6 of 7
%   share of each class     PMLB                     57    0.43    0.00      1.03     55 of 57
%                           repository               7     0.22    0.11      0.71     7 of 7
%   former defaults         simulations, balanced    16    0.99    0.92      1.00     16 of 16
%                           simulations, imbalanced  16    0.99    0.98      1.00     14 of 16
%                           repository               7     0.81    0.62      1.05     5 of 7
%   former defaults, tuned  simulations              32    0.99    0.94      1.00     31 of 32
%                           repository               7     0.98    0.85      1.06     4 of 7
%   Former defaults tuned by bartMachineCV, divided by the same untuned
%                           simulations              32    1.00    0.97      1.03     4 of 32
%                           repository               7     0.79    0.63      1.00     6 of 7
%
% *Table 5.* Classification with two classes: ratios of Brier scores (below 1: the first is better), with the settings of Table 2. The ratio of a
% simulated setting or a real data set is that of the mean scores over its data sets or folds; the table shows the median, the smallest and the largest
% of these ratios, and in how many settings or data sets it was below 1. Simulations: 100 data sets per setting against ranger, 10 otherwise.
%
% *More than two classes.* No method of _More than two classes_ is best everywhere, and random forests are often better on real data (Table 6). In the
% simulations every method beat ranger, by little, and the intervals of the class probabilities were conservative. On the real data the default,
% |"probit_independent"|, beat ranger only on |waveform| and |digit_rec|, and lost by most on |glass|, |wine_red| and the 26 letters. It is also the
% slowest method; |"sequential"| is the fastest. With |"sequential"| and the model of |BART::mbart|, the two packages had practically the same Brier
% scores.
%
%                      Classes  Brier       Brier   Brier   Brier   Seconds  Seconds  Seconds  Seconds
%                               score seq.  score   score   score   per fit  per fit  per fit  per fit
%                                           indep.  probit  ranger  seq.     indep.   probit   ranger
%   --------------------------------------------------------------------------------------------------
%   Simulations, 100 data sets
%   independent        3        0.557       0.559   0.557   0.564   0.6      1.6      0.7      0.1
%   utilities
%   correlated         3        0.437       0.442   0.440   0.453   0.5      1.4      0.6      0.1
%   utilities
%   ordered            4        0.634       0.635   0.635   0.638   1.0      2.3      1.2      0.1
%   classes
%   two rare           6        0.746       0.747   0.743   0.748   1.4      3.7      2.1      0.1
%   classes
%   many               26       0.939       0.937           0.947   6.2      17.0              0.2
%   classes
%   Real data, 10-fold cross-validation
%   iris               3        0.065       0.071   0.069   0.060   0.6      0.9      0.6      0.0
%   waveform           3        0.211       0.205   0.210   0.237   1.5      3.3      1.9      0.3
%   vehicle            4        0.308       0.310   0.278   0.294   1.0      1.9      1.2      0.1
%   glass              6        0.436       0.423   0.388   0.347   0.7      1.2      0.9      0.0
%   wineᵣed            6        0.504       0.507   0.506   0.434   3.2      6.2      4.4      0.2
%   digitᵣec           10       0.088       0.085           0.121   4.8      9.9               0.2
%   letterrecognition  26       0.477       0.424           0.330   8.2      20.4              0.2
%
% *Table 6.* Multiclass Brier score (the sum over the classes of the squared errors of the probabilities, averaged over the records) and seconds per
% fit with four chains, of |"sequential"| (seq.), |"probit_independent"| (indep., the default) and |"probit"| at bartMachine's defaults with 200 trees,
% and of ranger. |"probit"| was not run with ten or more classes. The simulations have $n = 500$, the real data at most 2,000 records. The standard
% error of a Brier score is at most 0.002 in the simulations and 0.025 on the real data. The 95% credible intervals of the class probabilities covered
% 95.8% to 99.4% in the simulations.

%% Packages in Python
% This comparison was made entirely in Python: bartmachine (the engine of this package, called from Python), bartz 0.15.0 and pymc-bart 0.14.0 were fit
% to the same data, each fit in a process of its own, on GitHub's Linux machines with four cores and no GPU (December 28, 2026, commit |4415b62|; 16 of
% the 18 real data sets again the next day, after a correction of the study's code for pymc-bart that changed no result of the other packages). The
% functions, sizes and settings of the simulations are those of the main study, with 10 data sets per setting drawn in Python; the real data are 12
% regression and 6 classification sets of the repository, on 3 to 10 folds. bartz was given the priors of bartMachine. Those of pymc-bart cannot all be
% matched: it sets the standard deviation of its leaf values itself, during the burn-in, and it centers $f$ at the mean of $y$. It was fit twice, with
% the trees, chains and iterations of the other packages, and with its own defaults (50 trees, of which a tenth is updated in an iteration, and 1,000
% iterations of burn-in and 1,000 kept in each of four chains).
%
%                                       bartmachine  bartz        pymc-bart same budget  pymc-bart its defaults
%   -----------------------------------------------------------------------------------------------------------
%   Error of bartmachine divided by the package's (below 1: bartmachine is better)
%   RMSE, 16 simulations                             0.99         0.95                   0.81
%   – bartmachine better                             9 of 16      10 of 16               13 of 16
%   RMSE, 12 real data sets                          0.99         0.94                   0.87
%   – bartmachine better                             7 of 12      10 of 12               10 of 12
%   Brier score, 32 simulations                      1.00         1.00                   1.00
%   – bartmachine better                             18 of 32     24 of 32               11 of 32
%   Brier score, 6 real data sets                    1.00         1.15                   1.10
%   – bartmachine better                             2 of 6       1 of 6                 1 of 6
%   Each package
%   Coverage of f, credible             98.6%        98.4%        95.5%                  91.7%
%   Coverage of y, prediction           95.6%        95.4%        94.6%                  96.9%
%   Coverage of P(Y = 1 | x), credible  98.4%        98.4%        90.0%                  95.6%
%   R̂ of f(x), regression               1.23         1.22         1.13                   1.43
%   Seconds per fit, n = 1,000          0.3          8.2          71.4                   9.9
%   – compiled before                   0.3          2.7          73.6                   9.0
%   CPU seconds per fit, n = 1,000      1.1          19.0         194.3                  26.3
%   Effective draws per CPU second      10.5         0.6          0.1                    0.2
%   Peak memory in MB, n = 1,000        37           675          6,758                  912
%   Seconds per fit by the number of rows, Friedman function (compiled before)
%   n = 1,000                           0.3 (0.3)    10.0 (2.7)   74 (78)                11 (10)
%   n = 10,000                          2.0 (2.0)    15.4 (9.2)   415 (436)              45 (45)
%   n = 100,000                         25.6 (24.5)  70.4 (61.9)  not run                not run
%
% *Table 7.* BART packages in Python: bartmachine with the model of the other packages (|sparse=False, sample_k=False|), bartz and pymc-bart, the
% latter with the same numbers of trees, chains and iterations (all trees updated in each) and with its defaults. The error ratios are medians over the
% settings or data sets. Coverage is the median over the fits of the simulations, for regression the well-specified ones, and $\hat{R}$ that of all
% regression simulations; times, memory and effective draws of $f(\mathbf{x})$ are medians over the well-specified regression simulations with
% $n = 1{,}000$. Seconds are for one fit in a new process, including what the package compiles for the data but not its import; "compiled before" is the
% same fit repeated in that process. The last rows are medians of three data sets.
%
% *bartz* has the same model, and it agrees with bartmachine: errors, coverage and convergence are about the same (Table 7). The largest differences
% on real data went both ways. On |cpu| the error of bartmachine was 21% higher, as against other packages with a grid of split values (Table 2), and on
% |pole| 13% lower. bartmachine was faster at every size, but its lead shrinks as the data grow: a fit with 1,000 rows took bartz 34 times as long, or 9
% times once it was compiled, and one with 100,000 rows 2.7 times as long. bartz is made for large data on a GPU, which was not tested here.
%
% *pymc-bart* was more accurate where $f$ is linear, with an error 32% below that of bartmachine for $n = 1{,}000$ (25% below that of its defaults).
% The reason is the size of the leaf values: pymc-bart reduces their standard deviation during the burn-in, here to 0.4 of ours. In a follow-up on the
% same data, bartmachine was as accurate with that standard deviation, which is $k$ of about 5, and |sample_k=True| closed about 80% of the gap. Such a
% large $k$ is no better default: for $n = 250$ it raised the error by about 20% on the Friedman and step functions. |bartMachineCV| has $k = 5$ in its
% grid for regression. pymc-bart was also more accurate in telling one letter from the others in |letterrecognition|: there the Brier score of
% bartmachine was 10 to 26% higher. The size of the leaf values does not explain this, and we do not know the reason. bartmachine at its defaults was
% better than pymc-bart on all four letters. In regression bartmachine was mostly more accurate, most clearly on the real data. With 300 predictors the
% credible intervals of $f$ of pymc-bart covered only 80 to 83% of its values, and 59 to 69% at its defaults. It was also by far the slowest and used
% the most memory. Its strength lies elsewhere, in likelihoods and models that the other packages do not offer. One correction was needed to compare it.
% Version 0.14.0 starts the tree sampler of every chain from the same seed and does not use PyMC's |random_seed| for it. As installed, the four chains
% of a classification were copies of one another, so that $\hat{R}$ could not show a lack of convergence. We gave each chain a seed of its own
% (|calibration/python_bakeoff/check_seeds.py| shows both).
%
% The defaults of bartmachine were again better than the model compared here, in all 16 settings of the regression simulations.

%% The other models
% Table 8 compares the models of _Extensions of the model_ and _Models built on the fits_ with the truth of simulations and with a package that fits the
% same kind of model. Their credible intervals mostly cover too much rather than too little. With the same model, bartMachine was about as accurate as
% the other packages: clearly better for heavily censored responses and with the variance forest, and at most slightly worse elsewhere. At its defaults
% it was clearly more accurate than BART for survival, competing risks and recurrent events, also on the same 10 data sets. The comparisons with other
% packages rest on 10 data sets each.
%
%   Model            Estimated      Defaults  Defaults  Same model  Same model  Other      Other    Other
%                                   RMSE      Cov.      RMSE        Cov.        package    package  package
%                                                                                          RMSE     Cov.
%   -------------------------------------------------------------------------------------------------------
%   Causal,          unit           0.346     97.8      0.329       97.6        bartCause  0.342    96.1
%   nonlinear        effects
%   Causal,          unit           0.352     98.5      0.395       96.9        bartCause  0.395    94.8
%   targeted         effects
%   Causal,          unit           0.091     96.2      0.101       96.2        bartCause  0.099    92.9
%   binary y         effects
%   Causal           unit           0.616     95.2      0.676       93.1        stochtree  0.715    87.2
%   forest           effects
%   Survival         survival       0.085     97.5      0.097       99.0        BART       0.096    98.5
%                    curve
%   Competing        incidence,     0.080     99.6      0.104       99.0        BART       0.102    99.2
%   risks            cause 1
%   Recurrent        intensity      0.025     99.6      0.039       99.1        BART       0.037    98.9
%   events
%   Hurdle           mean of y      0.895     99.6
%   Censored,        f(x)           0.269     99.3      0.279       99.2        BART       1.404    56.0
%   61%
%   Censored,        f(x)           0.194     99.4      0.184       99.6        BART       0.174    99.7
%   14%
%   Random           f(x) + b_g     0.565     98.3      0.653       98.2        dbarts     0.645    97.9
%   intercepts
%   Linear part      f(x)           0.204     99.4
%   Heteroskedastic  f(x)           0.436     98.5      0.506       98.3        stochtree  0.563    94.8
%   Ordinal,         probabilities  0.068     98.4
%   probit
%
% *Table 8.* RMSE and coverage in percent of the 95% credible intervals, against the truth of simulations with $n = 500$ (survival and competing risks
% 300; recurrent events 150 subjects). "Defaults": bartMachine with 200 trees and otherwise its defaults, 100 data sets. "Same model": with the model of
% the other package, on the first 10 data sets, as the other package. (For the Bayesian causal forest that is the default model on these 10 data sets.)
% The functions are |bartc| of bartCause; |surv.bart|, |crisk.bart|, |pbart| and |abart| of BART; |rbart_vi| of dbarts; and |bcf| and |bart| of
% stochtree.
%
% *Causal effects.* The intervals of the average effect cover at about their stated rate over 100 data sets, although the estimates have a small bias
% in two of the three simulations (Table 9). Under targeted selection, where treatment is more likely for units with a higher expected response, the
% causal forest of grf, which is not a BART model, was strongly biased and its interval nearly always missed. Coverage from 10 data sets says little
% more than that. The Bayesian causal forest (_Bayesian causal forests_) estimated the unit effects better than one forest with the treatment as a
% predictor, by most when the effect was the same for all units.
%
%   Simulation    Method         Sets  Average        Average      Average       Unit effects   Unit effects
%                                      effect Bias    effect Cov.  effect Width  RMSE           Cov.
%   --------------------------------------------------------------------------------------------------------
%   bartₘachine_causal and other packages, n = 500
%   nonlinear     bartMachine    100   -0.047         98           0.47          0.346 (0.006)  97.8
%                                      (0.010)
%                 – same model   10    -0.043         90           0.47          0.329 (0.020)  97.6
%                                      (0.035)
%                 bartCause      10    -0.032         90           0.44          0.342 (0.017)  96.1
%                                      (0.036)
%                 grf            10    -0.011         90           0.45          0.420 (0.015)  70.8
%                                      (0.041)
%   targeted      bartMachine    100   0.006 (0.014)  95           0.57          0.352 (0.008)  98.5
%   selection
%                 – same model   10    0.065 (0.045)  90           0.55          0.395 (0.031)  96.9
%                 bartCause      10    -0.023         100          0.55          0.395 (0.028)  94.8
%                                      (0.044)
%                 grf            10    0.418 (0.049)  10           0.51          0.555 (0.034)  60.9
%   binary y      bartMachine    100   -0.017         96           0.17          0.091 (0.002)  96.2
%                                      (0.004)
%                 – same model   10    -0.054         80           0.18          0.101 (0.004)  96.2
%                                      (0.011)
%                 bartCause      10    -0.048         100          0.17          0.099 (0.004)  92.9
%                                      (0.010)
%                 grf            10    -0.040         90           0.16          0.106 (0.004)  76.2
%                                      (0.009)
%   Bayesian causal forest and one forest with the treatment as a predictor
%   same effect,  causal forest  100   0.003 (0.015)  93           0.56          0.279 (0.009)  99.2
%   n = 500
%                 one forest     100   0.022 (0.014)  99           0.57          0.412 (0.009)  99.3
%   same effect,  causal forest  100   0.005 (0.006)  97           0.26          0.110 (0.004)  99.5
%   n = 2,000
%                 one forest     100   0.010 (0.006)  98           0.27          0.199 (0.005)  99.2
%   varying       causal forest  100   0.031 (0.015)  96           0.60          0.616 (0.011)  95.2
%   effect, n =
%   500
%                 one forest     100   0.056 (0.015)  94           0.60          0.652 (0.010)  96.8
%   varying       causal forest  100   0.002 (0.006)  98           0.26          0.308 (0.004)  96.1
%   effect, n =
%   2,000
%                 one forest     100   0.009 (0.006)  97           0.27          0.347 (0.004)  97.4
%
% *Table 9.* Effects of a binary treatment: bias, coverage and mean width of the 95% interval of the average effect, and RMSE and coverage for the
% effects of the units, over the number of data sets in the column "Sets". The simulations of the two parts differ; those of the second have targeted
% selection. "Same model": bartMachine with the model of bartCause.
%
% *Heteroskedastic BART.* The variance forest repairs the coverage where the noise is largest and improves the estimate of $f$ (Table 10). There is a
% price where the noise is constant: with many predictors and few records the RMSE of $f$ was clearly higher than with one $\sigma^2$. On the real
% |forestfires| data the intervals were much narrower but covered too little: a variance forest does not make a skewed response normal.
%
% *Censored responses.* Ignoring the censoring gives a large error and intervals of $f$ that miss it half of the time when most responses are
% censored. |abart| has a large error in that case too (Table 8). It was biased upward under heavy censoring in every use of it that we tried, while the
% two packages agree under light censoring.
%
% *Hurdle model.* It beat a plain model of $y$ in the simulation and on |forest_fires|. But there a plain model of $\log(1 + y)$ did as well, with a
% lower absolute error and narrower intervals.
%
% *Random intercepts.* They improve a little on giving the group to the trees as a factor. The intercepts are well estimated, but their variance is
% not: it is overestimated, and its interval misses the truth much too often, also with more records. Do not read $\tau^2$ as an estimate of the
% between-group variance when there are few groups.
%
%   Data                 Model              RMSE           Coverage f  Coverage y  Coverage y,  Width y
%                                                                                  noisiest
%   ---------------------------------------------------------------------------------------------------
%   Unequal variance
%   simulation, n = 500  one σ²             0.569 (0.005)  98.2        92.6        80.6         4.5
%                        variance forest    0.436 (0.004)  98.5        95.5        94.5         4.3
%   simulation, n =      one σ²             0.418 (0.004)  98.0        92.9        80.5         4.3
%   2,000
%                        variance forest    0.232 (0.001)  98.4        96.0        95.4         3.9
%   forestfires          one σ²             65.7 (12.0)                95.0                     139.6
%                        variance forest    47.3 (14.6)                91.3                     76.3
%   Equal variance, 300 predictors
%   simulation, n = 500  one σ²             0.815 (0.010)  99.1        96.5        96.5         5.7
%                        variance forest    0.993 (0.011)  98.5        96.9        96.9         6.4
%   simulation, n =      one σ²             0.393 (0.002)  98.9        95.6        95.6         4.3
%   2,000
%                        variance forest    0.399 (0.002)  98.8        96.0        96.0         4.5
%   Censored responses, n = 500
%   61% censored         ignored            0.929 (0.006)  51.7        97.9                     4.3
%                        modelled           0.269 (0.004)  99.3        94.9                     2.2
%   14% censored         ignored            0.267 (0.004)  97.9        98.3                     2.7
%                        modelled           0.194 (0.003)  99.4        94.9                     2.1
%   Many zeros
%   simulation, n = 500  plain model        1.466 (0.029)  98.3        94.6                     17.4
%                        hurdle model       0.895 (0.014)  99.6        97.3                     13.4
%   forest_fires         plain model        60.3 (13.2)                93.8                     128.3
%                        plain model of     45.8 (15.1)                94.6                     51.1
%                        log(1 + y)
%                        hurdle model       46.5 (14.6)                96.5                     96.3
%   20 groups
%   n = 500              group as a factor  0.598 (0.004)  98.0        94.5                     4.5
%                        random intercepts  0.565 (0.004)  98.3        94.4                     4.4
%   n = 2,000            group as a factor  0.349 (0.002)  98.5        95.2                     4.2
%                        random intercepts  0.345 (0.002)  98.5        95.0                     4.2
%   Variance of the 20 intercepts, true value 1: posterior mean in place of the RMSE, and coverage
%   τ², n = 500          random intercepts  1.59 (0.04)    82.0
%   τ², n = 2,000        random intercepts  1.60 (0.04)    77.0
%
% *Table 10.* The additions of _Extensions of the model_ and the hurdle model against bartMachine without them, all at the defaults with 200 trees.
% RMSE is that of $f$ or the mean of $y$ in the simulations and of $y$ on the real data. Coverage is that of the 95% credible intervals of $f$ and
% prediction intervals of $y$, also in the third of the data with the most noise, and the width is that of the prediction intervals (for censored
% responses on the logarithmic scale). 100 data sets each; 10 folds on the real data. The mean absolute errors on |forest_fires| are 24.9, 13.0 and
% 19.1, in the order of the rows, and the correlation of the estimated with the true intercepts is 0.973 for $n = 500$ and 0.994 for $n = 2{,}000$.
%
% *Ordinal responses.* The link matters for the intervals (Table 11). With the link that generated the data they are conservative. With the other link
% they cover too little, worst in the outer levels, and more data make it worse. The log loss hardly tells the two links apart.
%
%   Link of the data    Link used  RMSE           Coverage All levels  Coverage Worst  Log loss       Seconds
%                                                                      outer
%   ---------------------------------------------------------------------------------------------------------
%   probit, n = 500     probit     0.068 (0.001)  98.4                 98.3            1.172 (0.002)  0.4
%                       cloglog    0.077 (0.001)  90.0                 75.0            1.184 (0.002)  0.6
%   probit, n = 2,000   probit     0.043 (0.000)  99.2                 99.1            1.147 (0.002)  1.0
%                       cloglog    0.055 (0.000)  85.6                 68.6            1.164 (0.002)  1.8
%   cloglog, n = 500    cloglog    0.067 (0.001)  97.9                 98.1            1.167 (0.002)  0.6
%                       probit     0.075 (0.001)  91.2                 79.7            1.180 (0.002)  0.4
%   cloglog, n = 2,000  cloglog    0.041 (0.000)  99.2                 99.1            1.144 (0.002)  1.7
%                       probit     0.054 (0.000)  86.1                 73.6            1.159 (0.002)  1.0
%
% *Table 11.* Ordinal responses with four levels: RMSE of the class probabilities, coverage of their 95% credible intervals over all levels and in the
% worse covered of the two outer levels, log loss and seconds per fit, over 100 data sets.

%% Does the sampler draw from the right posterior?
% It does wherever we could check it. Good coverage alone would not show this, so Table 12 compares the draws with known answers, and the engines and
% versions with each other:
%
% * *Exact posteriors.* With six records all possible trees can be enumerated and the posterior computed exactly, by code that shares nothing with the engine. The configurations checked cover missing data, interaction constraints, the sparse prior, a sampled $k$, grids of cuts, every tree proposal, the linear part, random intercepts, censoring, the leaf updates of the second forests and both ordinal links. One of three runs with three trees exceeded our limit and a longer one did not, which we take for chance. The checks do find errors: a first version of |change_any_node| failed. Not checked in this way are the models with two forests as a whole.
%
% * *Simulation-based calibration.* Data are simulated from the prior, and the rank of the true value among the posterior draws must be uniform. It is when the prior is fixed in advance. In practice bartMachine sets its priors from the data, and its default is now the sparse prior, so the prior it uses is not the one the data of the approximate check were simulated from; the posterior is then slightly overconfident. Longer chains, more chains and other starting trees did not remove a similar excess in an earlier study with the Java engine; fixing the prior did.
%
% * *Versions.* The C++ engine reproduced the Java engine's trees when given its random numbers, and with its own the results of the calibration study changed no more than by chance. The exact simulation-based calibration, run with the Java engine, therefore speaks for the model with the former defaults in the present one too. The main change since is that of the defaults in version 2.3.0 (Table 4).
%
%   Check                   Compared               Size                   Result                  Engine
%   ----------------------------------------------------------------------------------------------------------
%   Exact posterior, one    frequencies of the     36 configurations, 16  all agree               2.3.0
%   tree                    trees                  or more chains of
%                                                  200,000 draws or more
%   Exact posterior, two    trees and σ²           twice 16 chains of     agree; mean of σ²       2.2.0
%   trees                                          200,000 draws          0.06076 exactly,
%                                                                         0.06085 and 0.06072 in
%                                                                         the chains
%   Exact posterior, three  trees and σ²           three runs, the last   two of three within     2.2.0
%   trees                                          of 32 chains of        the limit; mean of σ²
%                                                  400,000 draws          in the last 0.05853,
%                                                                         0.05851 exactly
%   Exact posterior,        trees, class           chains of 100,000      largest |z| 2.78        2.3.0
%   multinomial probit      probabilities,         draws                  (independent
%                           covariances                                   utilities) and 2.24
%                                                                         (correlated)
%   Simulation-based        f(x)                   1,500 data sets        coverage 94.8%; 19.9%   1.4.5
%   calibration, fixed                                                    of the ranks in the
%   prior                                                                 outer fifth (20%
%                                                                         expected; standard
%                                                                         error 0.2)
%                           σ²                     1,500 data sets        coverage 94.5%          1.4.5
%                                                                         (standard error 0.6)
%   The same, approximate   f(x)                   100 data sets          23.1% of the ranks in   2.3.0
%                                                                         the outer fifth
%                                                                         (standard error 0.8)
%   Same random numbers     trees and all numbers  32 models              same trees; largest     1.4.5, 2.0.0
%                                                                         relative difference 7
%                                                                         × 10⁻¹⁵
%   Same data               error, coverage,       3,309 comparisons      3.8% with p < 0.05,     1.4.5, 2.0.0
%                           width, convergence                            0.7% with p < 0.01
%
% *Table 12.* Checks of the sampler, and of the engines against each other. "Engine" is the version checked, or the two compared; 1.4.5 has the Java
% engine and 2.0.0 the first C++ engine. The "outer fifth" is the lowest and the highest tenth of the ranks.

%% Tests and tools for interpretation
% *Covariate tests.* |cov_importance_test| keeps its level, and is much weaker for classification than for regression (Table 13): it always found the
% predictors tested in regression, but with a binary response made from the same function it often missed the weak one and sometimes the strong one.
% With three classes, unordered or ordered, it found the strong one every time.
%
% *Linearity test.* |linearity_test| keeps its level, also when the noise has unequal variances. The test of earlier versions, which permuted the
% residuals, did not: one row of the table shows it on the same data, and is the reason for the present null distribution (_Is a linear model enough?_).
% A nonlinear part half as large as the noise is always found with $n = 500$, but with $n = 100$ often missed unless it is quadratic, and one a quarter
% as large is often missed with $n = 500$ too.
%
%                        Sets  Regression n = 250  Regression n = 500  Two classes n = 250  Two classes n = 500
%   -----------------------------------------------------------------------------------------------------------
%   covᵢmportanceₜest, no effect: should be at most about 5%
%   all predictors,      200   3.5                 3.0                 6.0                  3.0
%   response without
%   signal
%   one useless          200   3.5                 4.5                 4.0                  4.0
%   predictor (x₆)
%   covᵢmportanceₜest, an effect: should be high
%   all predictors       50    100.0               100.0               98.0                 100.0
%   a weak predictor     50    100.0               100.0               30.0                 66.0
%   (x₅)
%   a strong predictor   50    100.0               100.0               78.0                 92.0
%   (x₁)
%   covᵢmportanceₜest, n = 250: multiclass, ordinal
%   all predictors,      100   3.0                 3.0
%   response without
%   signal
%   one useless          100   3.0                 4.0
%   predictor (x₆)
%   all predictors       25    100.0               100.0
%   a weak predictor     25    68.0                76.0
%   (x₅)
%   a strong predictor   25    100.0               100.0
%   (x₁)
%   linearityₜest (first column: n = 100), linear f: at most about 5%
%   equal variance       200   3.5                 6.5
%   equal variance,      200   5.0                 2.0
%   correlated
%   predictors
%   unequal variance     200   4.0                 6.0
%   unequal variance,    200   1.0                 10.5
%   former test
%   linearityₜest (first column: n = 100), nonlinear part 1/4 of the noise
%   quadratic            100   25.0                65.0
%   quadratic,           100   26.0                71.0
%   correlated
%   predictors
%   interaction          100   9.0                 62.0
%   step                 100   15.0                54.0
%   Friedman's function  100   16.0                62.0
%   linearityₜest (first column: n = 100), nonlinear part 1/2 of the noise
%   quadratic            100   78.0                100.0
%   quadratic,           100   81.0                100.0
%   correlated
%   predictors
%   interaction          100   40.0                100.0
%   step                 100   55.0                100.0
%   Friedman's function  100   44.0                100.0
%
% *Table 13.* Percentage of data sets in which the tests rejected at the 5% level. |cov_importance_test|: Friedman's function with ten predictors, at
% the defaults. |linearity_test|: five predictors, at the defaults; the size of the nonlinear part is the standard deviation of what a linear model
% cannot capture, relative to that of the noise. With a nonlinear part as large as the noise the test rejected in at least 96% of the data sets in each
% of the five simulations, also with $n = 100$. The former test is that of the runs of December 21 (commit |e29ded5|). The standard error is at most 1.8
% points with 200 data sets (2.2 for the former test), 5.0 with 100, 6.7 with 50 and 9.3 with 25.
%
% *Variable selection.* All three rules keep their promises (Table 14). The Local rule's is for each predictor, so with ten useless ones it often
% selects at least one. _Variable selection by permutation_ discusses why the Global Max rule finds less.
%
% *Checks of the assumptions.* The error rates and power of the tests of constant variance and of independence are in _Constant variance_ and
% _Independence of the rows_.
%
% *Other tools.* The bands and intervals of the tools cover the truth, and the rankings found the useful predictors and interactions in every data
% set. The error of |k_fold_cv| is pessimistic; one reason is that each fold's model sees only four fifths of the records.
%
%                                                            Sets  n = 250  n = 500
%   ---------------------------------------------------------------------------------
%   varₛelection_byₚermute, no useful predictor: should be at most about 5%
%   Local: share of the useless predictors selected          100   3.7      4.5
%   Global Max: data sets with any selection                 100   4.0      3.0
%   Global SE: data sets with any selection                  100   4.0      2.0
%   Local: data sets with any selection (not bounded by 5%)  100   34.0     40.0
%   The same, share of the five useful of 20 predictors found: should be high
%   Local: Friedman's function, regression                   50    100.0    100.0
%   Global Max: Friedman's function, regression              50    95.2     88.8
%   Local: Friedman's function, two classes                  50    78.0     90.0
%   Global Max: Friedman's function, two classes             50    43.2     65.2
%   Local: small linear effects                              50    59.2     68.4
%   Global Max: small linear effects                         50    30.8     36.0
%   Coverage of 95% intervals
%   pdₚlot, three predictors                                 50             97.6–98.9
%   bartₘachine_hazardᵣatio, at each time                    50             95.2
%   bartₘachineₐftₛurvival, survival curves                  50             98.9–99.1
%   Data sets in which the useful ones are ranked first
%   interactionᵢnvestigator, two interactions                50             100
%   investigateᵥarᵢmportance, five of 20                     50             100
%   Error above that on new data
%   k_fold_cv (second column: n = 1,000)                     50    11.9     9.0
%
% *Table 14.* Variable selection and the tools for interpretation, in percent, at bartMachine's defaults (200 trees for the intervals). The standard
% error of the share of useful predictors found is at most 3.1 points.

%% Tuning, convergence and speed
% *Tuning.* The new defaults bring much of what tuning used to (Tables 4 and 5). The study tunes the former default model with |bartMachineCV|. That
% helped in the regression simulations and on the real classification data, but not on the real regression data or in the classification simulations.
% The new defaults, untuned, were better than the tuned former model in most simulations, and about level with it on the real classification data. The
% tuned model remained better where $f$ is linear. What tuning adds to the new defaults was not studied.
%
% *Convergence.* No package mixes well at these chain lengths: $\hat{R}$ is far above 1.01 (_Multiple chains_) for each of them (Table 2). With
% bartMachine's defaults the effective draws of $f(\mathbf{x})$ are few, fewer with more records. Every $\hat{R}$ is below 1.1 in about two thirds
% of the fits of the classification simulations and 42% of those of the PMLB tasks, but in few fits of the other data (Table 1). The coverage in that
% table was reached with chains like these.
%
% *Speed.* bartMachine was the fastest package, used the least memory and gave the most effective draws per CPU second, ahead of dbarts (Table 2).

%% The same results everywhere
% The same seed gives the same model, bit for bit, on every platform that we test. GitHub runs these checks regularly (the results are those of December
% 22, 2026):
%
% * R's tests compare seeded fits with stored results by |identical|, with one and two threads. They passed on Linux, macOS and Windows, on Linux also with the development and previous versions of R and with an R built without long doubles.
%
% * The packages of twelve other languages and the C interface reproduced the 60 predictions of a reference model in the last bit, on Linux, macOS and Windows (Swift and Erlang: not on Windows). Stata needs a license, so its plugin is tested there with a stand-in for Stata.
%
% * The engine's own tests passed with two compilers, on an ARM processor, and under tools that detect memory errors, undefined behavior and data races.
%
% These checks found real errors during the development of 2.3.0. On Windows the package crashed at the first model with several threads, and results
% differed in the last digits because a function of the system's mathematical library rounds incorrectly. Both are corrected.

%% Comparison of versions
% The change of engine did not change the results (last rows of Table 12). The change of the defaults in version 2.3.0 did, mostly for the better
% (Tables 4 and 5).

%% Limitations
% * The comparisons with other packages in the simulations rest on 10 replicates per setting, so differences of a few percent should not be over-interpreted. The other packages were not run on OpenML-CTR23 and PMLB.
%
% * The packages in Python were compared without a GPU, on fewer real data sets than those in R, and on three data sets per size in the study of time.
%
% * The 21 real regression data sets of Table 2 come from only 15 sources (the Boston housing data are in it five times). Counted by source, only the difference between bartMachine and BART is clearly more than chance.
%
% * Five of the eight simulated functions of the main study are the Friedman function in some form, and nearly all predictors are uniform. The simulations of Table 8 have one or two designs per model.
%
% * All fits of the main study have 200 trees and four chains; the default of bartMachine is 50 trees.
%
% * The study stops with an error only when prediction intervals cover too little or a test rejects too often by more than chance allows for the number of settings. All runs used here passed, but so did the earlier run with the former linearity test, which rejected too often with unequal variances: passing is weaker evidence than the numbers themselves.
%
% The full tables are in |calibration/REPORT.md|, |calibration/REPORT-extended.md| and |calibration/REPORT-python.md| in the repository. The study is
% rerun every month.

%% Interoperability
% This section shows how models move between the languages, what the package offers to other software that works with its models, and how AI assistants
% can use it.

%% Other languages
% The engine is written in C++ without any other language, and the same engine is in the package of every language of the table in the _Introduction_,
% besides a C interface for any other. Each package fits and predicts with it and offers the models of this page: regression, classification with two or
% more classes, a linear part and random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian causal forests, quantiles, errors of
% any shape, counts, causal effects, survival times, competing risks, recurrent events and responses with many zeros.
%
% All of them read and write the same model file (see _Model persistence across sessions and languages_). A model fitted in one language can therefore
% be loaded in any other with nothing lost: the file holds every tree of every kept posterior sample and the draws of $\sigma^2$, and the loaded model
% predicts bit for bit as the model that was saved. The engine draws its random numbers in the same way on every platform and for any number of threads,
% so the same data, settings and seed give the same model, and the same bytes in the file, in every language. The tests of every package check both
% against reference files that all must reproduce exactly.
%
% For instance, the model of _Model persistence across sessions and languages_, which any language can have fitted, is given the first four rows of its
% data from a file |x_new.csv|. R's |write.csv| writes 15 significant digits, and so does this code. Every language predicts the same four numbers from
% that file. Here the rows are written and read back, and the saved model predicts them:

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
check(5358, 'y_hat', yNew');
delete(csvFile); delete(modelFile);

%%
% The predictions agree bit for bit when the data agree bit for bit. The file |x_new.csv| has 15 significant digits, so the four numbers differ a little
% from those of the saved model above: a value rounded across a split point gives a different prediction, in every language alike.
%
% Nearly every function of R's package has a counterpart in the other languages, under the same name in the style of the language. The few things that
% only R has are listed, with the reasons, in |bindings/LANGUAGES.md| of the repository; the one kind of model among them is the experimental soft
% splits. The packages, their documentation and this vignette for each language are in the folders of the repository named after the languages, and on
% the website, <https://kapelner.github.io/bartMachine/>.

%% Other packages
% A model keeps its whole posterior: every tree of every kept iteration, and the draws of $\sigma^2$. Besides the functions of the previous sections,
% the toolbox gives this posterior in several ways that let other software work with it:
%
% * |bartMachineGetPosterior| returns the posterior draws of $f(\mathbf{x})$ (probabilities for classification), |getSigsqs| the draws of $\sigma^2$, and |getVarCountsOverChain| and |getVarPropsOverChain| the number, or proportion, of splits on each predictor in each draw.
% * |extractRawNodeData| returns the trees of a posterior draw as their nodes (split predictor, split value, leaf value, number of observations, and so on), and |nodePredictionTrainingDataIndices| and |getProjectionWeights| give the training observations in each leaf and the weights of the training responses in each prediction.
% * |bartMachineSave| writes all of the trees to a file whose layout is documented in |R/inst/model_file_format.md| of the repository.
%
% The draws can be passed to general tools for MCMC. Two visualization packages for R, bartMan (Inglis, Parnell and Hurley 2024) and bartXViz, read the
% models of R's package directly and draw their trees, the importance of variables and their interactions, and Shapley values. They need R, so only R's
% vignette shows them (<https://kapelner.github.io/bartMachine/articles/bartMachine.html>).

%% AI assistants
% AI assistants and agents can use bartMachine through the Model Context Protocol (MCP), an open standard by which an assistant calls the functions of a
% program. The server |bartmachine-mcp| comes in Python and in JavaScript, and R's package has one too. It is a program that the assistant starts
% itself, whatever language you use, for example in Claude Code:
%
%   claude mcp add bartmachine -- uvx bartmachine-mcp
%   claude mcp add bartmachine -- npx -y bartmachine-mcp
%
% One of the two lines is enough: the first needs Python's tool uv, the second Node. The server offers the models of this page, predictions with
% intervals, summaries, variable importance and selection, permutation tests, convergence diagnostics, partial dependence, cross-validation, and saving
% and loading the model file. The folder |mcp| of the repository has the details. For assistants that write code, the repository has an Agent Skill
% (folder |skills/bartmachine|) with tested recipes for the common tasks.

%% Discussion
% bartMachine implements Bayesian additive regression trees. Its goal is a fast, extensive and user-friendly implementation for a wide range of data
% analysts, in the language that they use, and more visibility of BART for a broader audience. We hope to have provided organized, well-documented
% open-source code, and we encourage the community to build on it.
%
% The toolbox brings the engine of bartMachine to MATLAB and Octave with the same models, the same numbers and the same files as in every other
% language. Since the original publication bartMachine has become much faster and has gained several chains with numerical convergence diagnostics,
% interaction constraints, reproducible seeding on any number of cores and platforms, an engine in C++ that needs no other software, and a model file
% that every language reads. Version 2.2.0 added a sparse prior on the split variables, draws of $k$, starts from good trees, splits on sets of levels
% and searches for hyperparameters. Version 2.3.0 made the sparse prior and, for two classes, the draws of $k$ the defaults, and added models for more
% than two classes, causal effects, survival and other responses.
%
% The numbers of this vignette are written for |check_vignette.py| when the environment variable |BARTMACHINE_VIGNETTE_NUMBERS| names a file:

target = getenv('BARTMACHINE_VIGNETTE_NUMBERS');
if ~isempty(target)
    fid = fopen(target, 'w'); fprintf(fid, '%s', jsonencode(VIGNETTE_NUMBERS)); fclose(fid);
end

%% Future work
% This section outlines what we plan to add. The versions and their order are a plan and may change; the file |ROADMAP.md| in the repository has the
% details and the current state. New models will be optional: unless they are turned on, the engine will keep fitting the model described here.
%
% *Done in version 2.3.0.* Causal effects, survival times, competing risks, recurrent events and responses with many zeros (see _Models built on the
% fits_); a linear part with random intercepts, censored and ordinal responses, heteroskedastic BART (Pratola et al. 2020) and Bayesian causal forests
% (Hahn, Murray and Carvalho 2020); classification with more than two classes (Kindo, Wang and Peña 2016); quantile BART, errors from a
% Dirichlet-process mixture, and log-linear trees for counts and for many classes; and the packages of the other languages.
%
% *Better defaults (2.3.0).* Two options of version 2.2.0 did as well as the old defaults or better on nearly all of 35 simulated and real data sets:
% the sparse Dirichlet prior, and for classification the draws of $k$. The study of _Calibration and other packages_ confirmed it: they lowered the
% error in all of its regression simulations and on most of its real classification data sets, with prediction intervals as well calibrated. So they are
% the defaults since version 2.3.0. BART chains mix slowly (see _Multiple chains_), so for version 2.2.0 we also tried proposals that move a split value
% a little (Pratola 2016) or draw it in proportion to its likelihood. They mixed better per iteration but not per second. We have no plans for particle
% Gibbs samplers (Lakshminarayanan, Roy and Teh 2015): after a start with trees grown from the root (He, Yalov and Hahn 2019; He and Hahn 2023), runs 80
% times as long lowered the RMSE by no more than 5%.
%
% *Other kinds of trees (2.4.0).* Soft splits (Linero and Yang 2018), which suit smooth functions better, stay an experimental option of R's package,
% the only one of its models that this toolbox does not have.
%
% *GPUs of all major vendors (2.3.0 and later).* Prediction passes every record down every tree of every posterior draw, which suits a graphics
% processing unit (GPU). Since version 2.3.0 posterior means, posterior draws and credible intervals can be computed on a GPU. On one that computes in
% double precision so can prediction intervals, the class probabilities and partial dependence of multiclass probit models, causal effects and
% projection weights. This is off by default: |setBartMachineGpu| with "auto" turns it on, and |bartMachineGpuStatus| says which device was used, or why
% it was the CPU. It needs a library that is not part of the toolbox and that the user has to build; the folder |gpu| of the repository has the sources
% and instructions. Without the library or a suitable GPU, and for small data, the CPU does the work. The code is written once, in CUDA, the language of
% NVIDIA devices, and the compiler AdaptiveCpp translates it for the device that it finds when the program runs (Alpay and Heuveline 2026). We have run
% it on an NVIDIA and an Intel device. On an Apple device, which computes in single precision only, we have run only a first version of the prediction
% code, and we have not yet run any of it on an AMD device. Tests on these two, and libraries that need not be built by the user, are planned.
%
% Building a model suits a GPU less. The Gibbs sampler updates one tree at a time, and each update needs the residuals left by the one before it, so the
% updates of a chain cannot run at the same time. Each is also small: a few passes over the data, which for most data sets take less time than starting
% a computation on a GPU. What runs in parallel is whole chains, for which a CPU with several cores is well suited. We measured what a tree update would
% cost if only its passes over the data ran on a GPU, and it was not worthwhile, so models are always built on the CPU. For very large data sets a
% sampler designed for a GPU reports large gains (Petrillo 2024), and we will examine whether that is worthwhile.
%
% *The packages of the languages (2.4.0).* They offer the models of R's package but for soft splits, with its printed summaries, convergence
% diagnostics, node functions and searches for hyperparameters. With version 2.4.0 they are to be published on the registries of the table in the
% _Introduction_.

%% Replication
% bartMachine is released at <https://github.com/kapelner/bartMachine>, under the MIT license (versions of R's package before 1.4.3 were released under
% the GPL-3). The results of the original article can be replicated with the scripts in the folder |bart_package_paper| of the repository. The numbers
% and figures of this vignette were produced by the same engine as R's, with a seed for every model; the main study of _Calibration and other packages_
% was run with a development version of 2.3.0 (commit |a5c75b0|), and the comparison on 35 data sets in _Future work_ with the engine of 2.2.0.

%% Acknowledgments
% We thank Richard Berk, Andreas Buja, Zachary Cohen, Ed George, Alex Goldstein, Shane Jensen, Abba Krieger and Robert DeRubeis for helpful discussions.
% We thank Simon Urbanek for his very generous help with the R package rJava, on which the versions of R's package before 2.0 were built. Adam Kapelner
% acknowledges support from the National Science Foundation's Graduate Research Fellowship Program.

%% References
% Ahmadiankalati, M, H Boury, P Subbarao, W Lou, and Z Lu. 2024. "Bayesian Additive Regression Trees for Predicting Childhood Asthma in the CHILD Cohort
% Study." _BMC Medical Research Methodology_ 24 (1): 262. <https://doi.org/10.1186/s12874-024-02376-2>.
%
% Alam, E, and A R Linero. 2025. "A Unified Bayesian Nonparametric Framework for Ordinal, Survival, and Density Regression Using the Complementary
% Log-Log Link." <https://doi.org/10.48550/arXiv.2502.00606>.
%
% Albert, J H, and S Chib. 1993. "<span class="nocase">Bayesian Analysis of Binary and Polychotomous Response Data</span>." _Journal of the American
% Statistical Association_ 88 (422): 669–79. <https://doi.org/10.1080/01621459.1993.10476321>.
%
% Alpay, A, and V Heuveline. 2026. "AdaptiveCpp Portable CUDA: A SYCL-Compatible CUDA Compiler for CPUs and GPUs from Multiple Vendors." In _Proceedings
% of the International Workshop on OpenCL and SYCL_, 1–12. Association for Computing Machinery. <https://doi.org/10.1145/3811257.3811262>.
%
% Asimovic, N, R K Ditlmann, and C Samii. 2024. "Estimating the Effect of Intergroup Contact over Years: Evidence from a Youth Program in Israel."
% _Political Science Research and Methods_ 12 (3): 475–93. <https://doi.org/10.1017/psrm.2024.8>.
%
% Austin, P C. 2009. "Balance Diagnostics for Comparing the Distribution of Baseline Covariates Between Treatment Groups in Propensity-Score Matched
% Samples." _Statistics in Medicine_ 28 (25): 3083–3107. <https://doi.org/10.1002/sim.3697>.
%
% Bache, K, and M Lichman. 2013. "UCI Machine Learning Repository." University of California, Irvine, School of Information; Computer
% Sciences. <https://archive.ics.uci.edu/ml>.
%
% Bergstra, J, and Y Bengio. 2012. "Random Search for Hyper-Parameter Optimization." _Journal of Machine Learning Research_ 13:
% 281–305. <https://jmlr.org/papers/v13/bergstra12a.html>.
%
% Besag, J, and P Clifford. 1991. "Sequential Monte Carlo p-Values." _Biometrika_ 78 (2): 301–4. <https://doi.org/10.1093/biomet/78.2.301>.
%
% Blackman, D, and S Vigna. 2021. "Scrambled Linear Pseudorandom Number Generators." _ACM Transactions on Mathematical Software_ 47 (4):
% 1–32. <https://doi.org/10.1145/3460772>.
%
% Blanchard, S J, T J Noseworthy, E Pancer, and M Poole. 2023. "Extraction of Visual Information to Predict Crowdfunding Success." _Production and
% Operations Management_ 32 (12): 4172–89. <https://doi.org/10.1111/poms.14083>.
%
% Blattenberger, G, and R Fowles. 2014. "Avalanche Forecasting: Using Bayesian Additive Regression Trees (BART)." In _Demand for Communications Services
% – Insights and Perspectives_, 211–27. Springer-Verlag.
%
% Bleich, J, A Kapelner, S T Jensen, and E I George. 2014. "Variable Selection for BART: An Application to Gene Regulation." _The Annals of Applied
% Statistics_ 8 (3): 1750–81. <https://doi.org/10.1214/14-aoas755>.
%
% Breiman, L. 2001. "Statistical Modeling: The Two Cultures." _Statistical Science_ 16 (3): 199–231. <https://doi.org/10.1214/ss/1009213726>.
%
% Chen, H, N Sachdeva, Z Huang, B van der Holst, W Manchester, A Jivani, S Zou, Y Chen, X Huan, and G Toth. 2025. "Decent Estimate of CME Arrival Time
% from a Data-Assimilated Ensemble in the Alfvén Wave Solar Atmosphere Model (DECADE-AWSoM)." _Space Weather_ 23 (1):
% e2024SW004165. <https://doi.org/10.1029/2024sw004165>.
%
% Chen, T, J Lehr, O Lavrova, and M Martinez-Ramon. 2016. "Distribution-Level Peak Load Prediction Based on Bayesian Additive Regression Trees." In
% _2016 IEEE Power and Energy Society General Meeting_, 1–5. <https://doi.org/10.1109/pesgm.2016.7741565>.
%
% Chipman, H A, E I George, and R E McCulloch. 2010. "BART: Bayesian Additive Regressive Trees." _The Annals of Applied Statistics_ 4 (1):
% 266–98. <https://doi.org/10.1214/09-aoas285>.
%
% Chipman, H A, and R E McCulloch. 2016. _BayesTree: Bayesian Additive Regression Trees_. <https://CRAN.R-project.org/package=BayesTree>.
%
% Cohen, Z D, T T Kim, H L Van, J J M Dekker, and E Driessen. 2020. "A Demonstration of a Multi-Method Variable Selection Approach for Treatment
% Selection: Recommending Cognitive-Behavioral Versus Psychodynamic Therapy for Mild to Moderate Adult Depression." _Psychotherapy Research_ 30 (2):
% 137–50. <https://doi.org/10.1080/10503307.2018.1563312>.
%
% Cowles, M K. 1996. "Accelerating Monte Carlo Markov Chain Convergence for Cumulative-Link Generalized Linear Models." _Statistics and Computing_ 6
% (2): 101–11. <https://doi.org/10.1007/BF00162520>.
%
% Dagum, L, and R Menon. 1998. "OpenMP: An Industry Standard API for Shared-Memory Programming." _IEEE Computational Science and Engineering_ 5 (1):
% 46–55. <https://doi.org/10.1109/99.660313>.
%
% Damien, P, P Dellaportas, NG Polson, and DA Stephens. 2013. _Bayesian Theory and Applications_. 1st ed. Oxford University Press.
%
% Davidson, R, and E Flachaire. 2008. "The Wild Bootstrap, Tamed at Last." _Journal of Econometrics_ 146 (1):
% 162–69. <https://doi.org/10.1016/j.jeconom.2008.08.003>.
%
% Dehghani, N L, S Zamanian, and A Shafieezadeh. 2021. "Adaptive Network Reliability Analysis: Methodology and Applications to Power Grid." _Reliability
% Engineering & System Safety_ 216: 107973. <https://doi.org/10.1016/j.ress.2021.107973>.
%
% Deshpande, S K. 2025. "<span class="nocase">flexBART</span>: Flexible Bayesian Regression Trees with Categorical Predictors." _Journal of
% Computational and Graphical Statistics_ 34 (3): 1117–26. <https://doi.org/10.1080/10618600.2024.2431072>.
%
% Deshpande, S K, G Perrett, R Yee, C Balocchi, and J Hill. 2026. _<span class="nocase">flexBART</span>_. <https://CRAN.R-project.org/package=flexBART>.
%
% Ding, Y, and J S Simonoff. 2010. "<span class="nocase">An Investigation of Missing Data Methods for Classification Trees Applied to Binary Response
% Data</span>." _Journal of Machine Learning Research_ 11: 131–70.
%
% Dorie, V, H A Chipman, and R E McCulloch. 2026. _<span class="nocase">dbarts</span>: Discrete Bayesian Additive Regression Trees
% Sampler_. <https://CRAN.R-project.org/package=dbarts>.
%
% Dorie, V, G Perrett, J L Hill, and B Goodrich. 2022. "Stan and BART for Causal Inference: Estimating Heterogeneous Treatment Effects Using the Power
% of Stan and the Flexibility of Machine Learning." _Entropy_ 24 (12): 1782. <https://doi.org/10.3390/e24121782>.
%
% Durbin, James, and Geoffrey S. Watson. 1950. "Testing for Serial Correlation in Least Squares Regression. I." _Biometrika_ 37 (3/4):
% 409–28. <https://doi.org/10.2307/2332391>.
%
% Eddelbuettel, D, and R François. 2011. "Rcpp: Seamless R and C++ Integration." _Journal of Statistical Software_ 40 (8):
% 1–18. <https://doi.org/10.18637/jss.v040.i08>.
%
% Eliashberg, J. 2010. "Green-Lighting Movie Scripts: Revenue Forecasting and Risk Management." PhD thesis, University of Pennsylvania.
%
% Fischer, S F, L Harutyunyan, M Feurer, and B Bischl. 2023. "OpenML-CTR23 – a Curated Tabular Regression Benchmarking Suite." In _AutoML Conference
% 2023 (Workshop)_. <https://www.openml.org/s/353>.
%
% Freedman, D, and D Lane. 1983. "A Nonstochastic Interpretation of Reported Significance Levels." _Journal of Business & Economic Statistics_ 1 (4):
% 292–98. <https://doi.org/10.1080/07350015.1983.10509354>.
%
% Friedman, J H. 1991. "Multivariate Adaptive Regression Splines." _The Annals of Statistics_ 19: 1–67. <https://doi.org/10.1214/aos/1176347963>.
%
% ———. 2001. "Greedy Function Approximation: A Gradient Boosting Machine." _The Annals of Statistics_ 29 (5):
% 1189–1232. <https://doi.org/10.1214/aos/1013203451>.
%
% ———. 2002. "Stochastic Gradient Boosting." _Computational Statistics & Data Analysis_ 38 (4): 367–78. <https://doi.org/10.1016/s0167-9473(01)00065-2>.
%
% Gelman, A, J B Carlin, H S Stern, and D B Rubin. 2004. _Bayesian Data Analysis_. 2nd ed. Chapman & Hall / CRC.
%
% Gelman, A, X L Meng, and H Stern. 1996. "Posterior Predictive Assessment of Model Fitness via Realized Discrepancies." _Statistica Sinica_ 6 (4):
% 733–60.
%
% Geman, S, and D Geman. 1984. "Stochastic Relaxation, Gibbs Distributions, and the Bayesian Restoration of Images." _IEEE Transaction on Pattern
% Analysis and Machine Intelligence_ 6: 721–41. <https://doi.org/10.1109/tpami.1984.4767596>.
%
% George, E, P Laud, B Logan, R McCulloch, and R Sparapani. 2019. "Fully Nonparametric Bayesian Additive Regression Trees." In _Topics in
% Identification, Limited Dependent Variables, Partial Observability, Experimentation, and Flexible Modeling: Part b_, 40B:89–110. Advances in
% Econometrics. Emerald. <https://doi.org/10.1108/S0731-90532019000040B006>.
%
% Geweke, J. 1992. "Evaluating the Accuracy of Sampling-Based Approaches to the Calculation of Posterior Moments." In _Bayesian Statistics 4_, edited by
% J M Bernardo, J O Berger, A P Dawid, and A F M Smith, 169–93. Oxford University Press.
%
% Gneiting, T, F Balabdaoui, and A E Raftery. 2007. "Probabilistic Forecasts, Calibration and Sharpness." _Journal of the Royal Statistical Society B_
% 69 (2): 243–68. <https://doi.org/10.1111/j.1467-9868.2007.00587.x>.
%
% Goodwin, D J, D A Kane, K Dhakal, K R Covey, C Bettigole, J Hanle, J A Ortega-S., H L Perotto-Baldivieso, W E Fox, and D R Tolleson. 2022. "Can
% Low-Cost, Handheld Spectroscopy Tools Coupled with Remote Sensing Accurately Estimate Soil Organic Carbon in Semi-Arid Grazing Lands?" _Soil Systems_
% 6 (2): 38. <https://doi.org/10.3390/soilsystems6020038>.
%
% Graf, E, C Schmoor, W Sauerbrei, and M Schumacher. 1999. "Assessment and Comparison of Prognostic Classification Schemes for Survival Data."
% _Statistics in Medicine_ 18 (17–18): 2529–45.
%
% Hahn, P R, J S Murray, and C M Carvalho. 2020. "Bayesian Regression Tree Models for Causal Inference: Regularization, Confounding, and Heterogeneous
% Effects (with Discussion)." _Bayesian Analysis_ 15 (3): 965–1056. <https://doi.org/10.1214/19-BA1195>.
%
% Harrell, F E, K L Lee, and D B Mark. 1996. "Multivariable Prognostic Models: Issues in Developing Models, Evaluating Assumptions and Adequacy, and
% Measuring and Reducing Errors." _Statistics in Medicine_ 15 (4): 361–87.
%
% Hastie, T, and R Tibshirani. 2000. "Bayesian Backfitting." _Statistical Science_ 15 (3): 196–213. <https://doi.org/10.1214/ss/1009212815>.
%
% Hastings, W K. 1970. "<span class="nocase">Monte Carlo Sampling Methods Using Markov Chains and Their Applications</span>." _Biometrika_ 57 (1):
% 97–109. <https://doi.org/10.2307/2334940>.
%
% He, J, and P R Hahn. 2023. "Stochastic Tree Ensembles for Regularized Nonlinear Regression." _Journal of the American Statistical Association_ 118
% (541): 551–70. <https://doi.org/10.1080/01621459.2021.1942012>.
%
% He, J, S Yalov, and P R Hahn. 2019. "XBART: Accelerated Bayesian Additive Regression Trees." In _Proceedings of the 22nd International Conference on
% Artificial Intelligence and Statistics_, 89:1130–38. Proceedings of Machine Learning Research. <https://proceedings.mlr.press/v89/he19a.html>.
%
% Hemerik, J, J J Goeman, and L Finos. 2020. "Robust Testing in Generalized Linear Models by Sign Flipping Score Contributions." _Journal of the Royal
% Statistical Society: Series B_ 82 (3): 841–64. <https://doi.org/10.1111/rssb.12369>.
%
% Herren, D, R Hahn, J Murray, C Carvalho, and J He. 2026. _<span class="nocase">stochtree</span>: Stochastic Tree Ensembles (XBART and BART) for
% Supervised Learning and Causal Inference_. <https://CRAN.R-project.org/package=stochtree>.
%
% Hill, J L. 2011. "Bayesian Nonparametric Modeling for Causal Inference." _Journal of Computational and Graphical Statistics_ 20 (1):
% 217–40. <https://doi.org/10.1198/jcgs.2010.08162>.
%
% Hill, J, and Y S Su. 2013. "Assessing Lack of Common Support in Causal Inference Using Bayesian Nonparametrics: Implications for Evaluating the Effect
% of Breastfeeding on Children's Cognitive Outcomes." _The Annals of Applied Statistics_ 7 (3): 1386–1420. <https://doi.org/10.1214/13-AOAS630>.
%
% Inglis, A, A Parnell, and C Hurley. 2024a. _<span class="nocase">bartMan</span>: Create Visualisations for BART
% Models_. <https://CRAN.R-project.org/package=bartMan>.
%
% ———. 2024b. "Visualisations for Bayesian Additive Regression Trees." _Journal of Data Science, Statistics, and Visualisation_ 4 (1).
%
% Jamieson, K, and A Talwalkar. 2016. "Non-Stochastic Best Arm Identification and Hyperparameter Optimization." In _Proceedings of the 19th
% International Conference on Artificial Intelligence and Statistics_, 51:240–48. PMLR. <https://proceedings.mlr.press/v51/jamieson16.html>.
%
% Jones, D R, M Schonlau, and W J Welch. 1998. "Efficient Global Optimization of Expensive Black-Box Functions." _Journal of Global Optimization_ 13
% (4): 455–92. <https://doi.org/10.1023/A:1008306431147>.
%
% Kapelner, A, and J Bleich. 2015. "Prediction with Missing Data via Bayesian Additive Regression Trees." _Canadian Journal of Statistics_ 43 (2):
% 224–39. <https://doi.org/10.1002/cjs.11248>.
%
% ———. 2016. "<span class="nocase">bartMachine</span>: Machine Learning with Bayesian Additive Regression Trees." _Journal of Statistical Software_ 70
% (4): 1–40. <https://doi.org/10.18637/jss.v070.i04>.
%
% Kibler, D F, D W Aha, and M K Albert. 1989. "Instance Based Prediction of Real Valued Attributes." _Computational Intelligence_
% 5: 51. <https://doi.org/10.1111/j.1467-8640.1989.tb00315.x>.
%
% Kindo, B P, H Wang, T Hanson, and E A Peña. 2016. "Bayesian Quantile Additive Regression Trees." _arXiv Preprint arXiv:1607.02676_.
%
% Kindo, B P, H Wang, and E A Peña. 2016. "Multinomial Probit Bayesian Additive Regression Trees." _Stat_ 5 (1):
% 119–31. <https://doi.org/10.1002/sta4.110>.
%
% Koenker, Roger. 1981. "A Note on Studentizing a Test for Heteroscedasticity." _Journal of Econometrics_ 17 (1):
% 107–12. <https://doi.org/10.1016/0304-4076(81)90062-2>.
%
% Kozumi, H, and G Kobayashi. 2011. "Gibbs Sampling Methods for Bayesian Quantile Regression." _Journal of Statistical Computation and Simulation_ 81
% (11): 1565–78. <https://doi.org/10.1080/00949655.2010.496117>.
%
% Küfner, B, J W Sakshaug, and S Zins. 2022. "Analysing Establishment Survey Non-Response Using Administrative Data and Machine Learning." _Journal of
% the Royal Statistical Society A_ 185 (Supplement 2): S310–42. <https://doi.org/10.1111/rssa.12942>.
%
% Lakshminarayanan, B, D M Roy, and Y W Teh. 2015. "Particle Gibbs for Bayesian Additive Regression Trees." In _Proceedings of the 18th International
% Conference on Artificial Intelligence and Statistics_, 38:553–61. Proceedings of Machine Learning
% Research. <https://proceedings.mlr.press/v38/lakshminarayanan15.html>.
%
% Lee, D, and E Lee. 2026. _<span class="nocase">bartXViz</span>: Visualization of BART and BARP Using
% SHAP_. <https://CRAN.R-project.org/package=bartXViz>.
%
% Liaw, A, and M Wiener. 2002. "Classification and Regression by <span class="nocase">randomForest</span>." _R News_ 2 (3):
% 18–22. <https://CRAN.R-project.org/doc/Rnews/>.
%
% Linero, A R. 2018. "Bayesian Regression Trees for High-Dimensional Prediction and Variable Selection." _Journal of the American Statistical
% Association_ 113 (522): 626–36. <https://doi.org/10.1080/01621459.2016.1264957>.
%
% Linero, A R, D Sinha, and S R Lipsitz. 2020. "Semiparametric Mixed-Scale Models Using Shared Bayesian Forests." _Biometrics_ 76 (1):
% 131–44. <https://doi.org/10.1111/biom.13107>.
%
% Linero, A R, and Y Yang. 2018. "Bayesian Regression Tree Ensembles That Adapt to Smoothness and Sparsity." _Journal of the Royal Statistical Society,
% Series B_ 80 (5): 1087–1110. <https://doi.org/10.1111/rssb.12293>.
%
% Liu, R Y. 1988. "Bootstrap Procedures Under Some Non-I.I.D. Models." _The Annals of Statistics_ 16 (4):
% 1696–1708. <https://doi.org/10.1214/aos/1176351062>.
%
% Ljung, Greta M., and George E. P. Box. 1978. "On a Measure of Lack of Fit in Time Series Models." _Biometrika_ 65 (2):
% 297–303. <https://doi.org/10.1093/biomet/65.2.297>.
%
% Mammen, E. 1993. "Bootstrap and Wild Bootstrap for High Dimensional Linear Models." _The Annals of Statistics_ 21 (1):
% 255–85. <https://doi.org/10.1214/aos/1176349025>.
%
% McCulloch, R E, N G Polson, and P E Rossi. 2000. "A Bayesian Analysis of the Multinomial Probit Model with Fully Identified Parameters." _Journal of
% Econometrics_ 99 (1): 173–93. <https://doi.org/10.1016/S0304-4076(00)00034-8>.
%
% Meyer, H, and E Pebesma. 2021. "Predicting into Unknown Space? Estimating the Area of Applicability of Spatial Prediction Models." _Methods in Ecology
% and Evolution_ 12 (9): 1620–33. <https://doi.org/10.1111/2041-210X.13650>.
%
% Moran, Patrick A. P. 1950. "Notes on Continuous Stochastic Phenomena." _Biometrika_ 37 (1/2): 17–23. <https://doi.org/10.2307/2332142>.
%
% Murray, J S. 2021. "Log-Linear Bayesian Additive Regression Trees for Multinomial Logistic and Count Regression Models." _Journal of the American
% Statistical Association_ 116 (534): 756–69. <https://doi.org/10.1080/01621459.2020.1813587>.
%
% Neyman, J. 1937. "‘Smooth Test' for Goodness of Fit." _Skandinavisk Aktuarietidskrift_ 20 (3–4):
% 149–99. <https://doi.org/10.1080/03461238.1937.10404821>.
%
% Olson, R S, W La Cava, P Orzechowski, R J Urbanowicz, and J H Moore. 2017. "PMLB: A Large Benchmark Suite for Machine Learning Evaluation and
% Comparison." _BioData Mining_ 10: 36. <https://doi.org/10.1186/s13040-017-0154-4>.
%
% Petrillo, G. 2024. "Very Fast Bayesian Additive Regression Trees on GPU." <https://doi.org/10.48550/arXiv.2410.23244>.
%
% Phipson, B, and G K Smyth. 2010. "Permutation P-Values Should Never Be Zero: Calculating Exact P-Values When Permutations Are Randomly Drawn."
% _Statistical Applications in Genetics and Molecular Biology_ 9 (1): Article 39. <https://doi.org/10.2202/1544-6115.1585>.
%
% Pratola, M T. 2016. "Efficient Metropolis–Hastings Proposal Mechanisms for Bayesian Regression Tree Models." _Bayesian Analysis_ 11 (3):
% 885–911. <https://doi.org/10.1214/16-BA999>.
%
% Pratola, M T, H A Chipman, E I George, and R E McCulloch. 2020. "Heteroscedastic BART via Multiplicative Regression Trees." _Journal of Computational
% and Graphical Statistics_ 29 (2): 405–17. <https://doi.org/10.1080/10618600.2019.1677243>.
%
% Pratola, M T, H A Chipman, D Higdon, R E McCulloch, and W Rust. 2013. "Parallel Bayesian Additive Regression Trees." University of Chicago.
%
% Quiroga, M, P G Garay, J M Alonso, J M Loyola, and O A Martin. 2022. "Bayesian Additive Regression Trees for Probabilistic Programming." _arXiv
% Preprint_. <https://doi.org/10.48550/arXiv.2206.03619>.
%
% R Core Team. 2016. _R: A Language and Environment for Statistical Computing_. Vienna, Austria: R Foundation for Statistical
% Computing. <https://www.R-project.org/>.
%
% Schwartz, M H, A J Ries, A G Georgiadis, and H Kainz. 2024. "Demonstrating the Utility of Instrumented Gait Analysis in the Treatment of Children with
% Cerebral Palsy." _PLOS ONE_ 19 (4): e0301230. <https://doi.org/10.1371/journal.pone.0301230>.
%
% Sparapani, R A, B R Logan, R E McCulloch, and P W Laud. 2016. "Nonparametric Survival Analysis Using Bayesian Additive Regression Trees (BART)."
% _Statistics in Medicine_ 35 (16): 2741–53. <https://doi.org/10.1002/sim.6893>.
%
% ———. 2020. "Nonparametric Competing Risks Analysis Using Bayesian Additive Regression Trees." _Statistical Methods in Medical Research_ 29 (1):
% 57–77. <https://doi.org/10.1177/0962280218822140>.
%
% Sparapani, R A, L E Rein, S S Tarima, T A Jackson, and J R Meurer. 2020. "Non-Parametric Recurrent Events Analysis with BART and an Application to the
% Hospital Admissions of Patients with Diabetes." _Biostatistics_ 21 (1): 69–85. <https://doi.org/10.1093/biostatistics/kxy032>.
%
% Sparapani, R, C Spanbauer, and R E McCulloch. 2021. "Nonparametric Machine Learning and Efficient Computation with Bayesian Additive Regression Trees:
% The BART R Package." _Journal of Statistical Software_ 97 (1): 1–66. <https://doi.org/10.18637/jss.v097.i01>.
%
% Spiegelhalter, D J. 1986. "Probabilistic Prediction in Patient Management and Clinical Trials." _Statistics in Medicine_ 5 (5):
% 421–33. <https://doi.org/10.1002/sim.4780050506>.
%
% Steiner, H E, J B Giles, H K Patterson, J Feng, N El Rouby, K Claudio, L R Marcatto, et al. 2021. "Machine Learning for Prediction of Stable Warfarin
% Dose in US Latinos and Latin Americans." _Frontiers in Pharmacology_ 12: 749786. <https://doi.org/10.3389/fphar.2021.749786>.
%
% Sun, Q, A Burrell, K Barrett, E Kukavskaya, L Buryak, J Kaduk, and R Baxter. 2021. "Climate Variability May Delay Post-Fire Recovery of Boreal Forest
% in Southern Siberia, Russia." _Remote Sensing_ 13 (12): 2247. <https://doi.org/10.3390/rs13122247>.
%
% Taddy, M A, R B Gramacy, and N G Polson. 2011. "<span class="nocase">Dynamic Trees for Learning and Design</span>." _Journal of the American
% Statistical Association_ 106 (493): 109–23. <https://doi.org/10.1198/jasa.2011.ap09769>.
%
% Tan, Y S, O Ronen, T Saarinen, and B Yu. 2024. "On the Computational Efficiency of Bayesian Additive Regression Trees: An Asymptotic
% Analysis." <https://doi.org/10.48550/arXiv.2406.19958>.
%
% Touzani, S, J Granderson, D Jump, and D Rebello. 2019. "Evaluation of Methods to Assess the Uncertainty in Estimated Energy Savings." _Energy and
% Buildings_ 193: 216–25. <https://doi.org/10.1016/j.enbuild.2019.03.041>.
%
% Twala, B, M Jones, and D J Hand. 2008. "<span class="nocase">Good Methods for Coping with Missing Data in Decision Trees</span>." _Pattern Recognition
% Letters_ 29 (7): 950–56. <https://doi.org/10.1016/j.patrec.2008.01.010>.
%
% Urbanek, S. 2026. _<span class="nocase">rJava</span>: Low-Level R to Java Interface_. <https://doi.org/10.32614/CRAN.package.rJava>.
%
% VanderWeele, T J, and O A Arah. 2011. "Bias Formulas for Sensitivity Analysis of Unmeasured Confounding for General Outcomes, Treatments, and
% Confounders." _Epidemiology_ 22 (1): 42–52. <https://doi.org/10.1097/EDE.0b013e3181f74493>.
%
% Vehtari, A, A Gelman, and J Gabry. 2017. "Practical Bayesian Model Evaluation Using Leave-One-Out Cross-Validation and WAIC." _Statistics and
% Computing_ 27 (5): 1413–32. <https://doi.org/10.1007/s11222-016-9696-4>.
%
% Vehtari, A, A Gelman, D Simpson, B Carpenter, and P-C Bürkner. 2021. "Rank-Normalization, Folding, and Localization: An Improved $\widehat{R}$ for
% Assessing Convergence of MCMC." _Bayesian Analysis_ 16 (2): 667–718. <https://doi.org/10.1214/20-BA1221>.
%
% White, Halbert. 1980. "A Heteroskedasticity-Consistent Covariance Matrix Estimator and a Direct Test for Heteroskedasticity." _Econometrica_ 48 (4):
% 817–38. <https://doi.org/10.2307/1912934>.
%
% Wright, M N, and A Ziegler. 2017. "<span class="nocase">ranger</span>: A Fast Implementation of Random Forests for High Dimensional Data in C++ and
% R." _Journal of Statistical Software_ 77 (1): 1–17. <https://doi.org/10.18637/jss.v077.i01>.
%
% Wu, C F J. 1986. "Jackknife, Bootstrap and Other Resampling Methods in Regression Analysis." _The Annals of Statistics_ 14 (4):
% 1261–95. <https://doi.org/10.1214/aos/1176350142>.
%
% Xu, Y, J Hogan, M Daniels, R Kantor, and A Mwangi. 2025. "Augmentation Samplers for Multinomial Probit Bayesian Additive Regression Trees." _Journal
% of Computational and Graphical Statistics_ 34 (2): 498–508. <https://doi.org/10.1080/10618600.2024.2388605>.
%
% Yang, Y, H J Wang, and X He. 2016. "Posterior Inference in Bayesian Quantile Regression with Asymmetric Laplace Likelihood." _International
% Statistical Review_ 84 (3): 327–44. <https://doi.org/10.1111/insr.12114>.
%
% Zhou, Q, and J Liu. 2008. "Extracting Sequence Features to Predict Protein-DNA Interactions: A Comparative Study." _Nucleic Acids Research_ 36 (12):
% 4137–48. <https://doi.org/10.1093/nar/gkn361>.

% BEGIN THEORY appendix (made by doc/make_vignette.py from bindings/vignette/theory.md: do not edit)
%% Appendix: Sampling to Modify Tree Structure
% This section provides details on the implementation of Equation (3) (steps 1, 3, ..., $2m-1$), the Metropolis-Hastings step for sampling new
% trees. Recall from Section _Posterior Distribution and Prediction_ that trees can be altered via growing new child nodes from an existing
% terminal node, pruning two terminal nodes such that their parent becomes terminal, or changing the splitting rule in a node.
%
% Below is the Metropolis ratio (Gelman et al. 2004, 291) where the parameter sampled is the tree and the data are the responses unexplained
% by other trees denoted by $\mathbf{R}$. We denote the new, proposal tree with an asterisk and the original tree without the asterisk.
%
% $$\begin{array}{rcl} r = \frac{\mathrm{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} \frac{\mathrm{P}\left(\mathcal{T}_{*}~|~\mathbf{R}, \sigma^2\right)}{\mathrm{P}\left(\mathcal{T}_{}~|~\mathbf{R}, \sigma^2\right)}. \end{array} \qquad (8)$$
%
% We accept a draw from the posterior distribution of trees if a draw from a standard uniform distribution is less than the value of $r$.
% Immediately we note that it is difficult (if not impossible) to calculate the posterior probabilities for the trees themselves. Instead, we
% employ Bayes' rule,
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{}~|~\mathbf{R}, \sigma^2\right) = \frac{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{}, \sigma^2\right) \mathrm{P}\left(\mathcal{T}_{}~|~\sigma^2\right)}{\mathrm{P}\left(\mathbf{R}~|~\sigma^2\right)}, \end{array}$$
%
% and plug the result into Equation (8) to obtain:
%
% $$\begin{array}{rcl} r &=& \underbrace{\frac{\mathrm{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)}}_{\mbox{transition ratio}} ~~~\times~~~ \underbrace{\frac{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{}, \sigma^2\right)}}_{\mbox{likelihood ratio}} ~~~\times \underbrace{\frac{\mathrm{P}\left(\mathcal{T}_{*}\right)}{\mathrm{P}\left(\mathcal{T}_{}\right)}}_{\mbox{tree structure ratio}}. \end{array}$$
%
% Note that the probability of the tree structure is independent of $\sigma^2$.
%
% The goal of this section is to explicitly calculate $r$ for all possible tree proposals --- GROW, PRUNE and CHANGE. For each proposal, the
% calculations are organized into separate sections detailing each of the three ratios --- transition, likelihood and tree structure. Note
% that our actual implementation uses the following expressions in log form for numerical accuracy.

%% Grow Proposal
% *Transition Ratio*
%
% Transitioning from the original tree to a new tree involves growing two child nodes from a current terminal node:
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) &=& \mathrm{P}\left(\mbox{GROW}\right) \mathrm{P}\left(\mbox{selecting $\eta$ to grow from}\right) \times \\ \nonumber && \mathrm{P}\left(\mbox{selecting the $j$th attribute to split on}\right) \times \\ \nonumber && \mathrm{P}\left(\mbox{selecting the $i$th value to split on}\right) \\ \nonumber &=& \mathrm{P}\left(\mbox{GROW}\right) \frac{1}{|\mathcal{G}(\mathcal{T}_{})|} \frac{1}{p_{\mbox{adj}}(\eta)} \frac{1}{n_{j\cdot\mbox{adj}}(\eta)}. \end{array} \qquad (9)$$
%
% A terminal node is _growable_ if it has at least two observations and some predictor has two or more distinct values among them; we write
% $g(\eta) = 1$ if $\eta$ is growable and $g(\eta) = 0$ otherwise, and $\mathcal{G}(\mathcal{T}_{})$ for the set of growable terminal nodes of
% $\mathcal{T}_{}$. We choose one of the $|\mathcal{G}(\mathcal{T}_{})|$ growable terminal nodes uniformly, which we denote the $\eta$th node,
% and then we pick an attribute and split point. $p_{\mbox{adj}}(\eta)$ denotes the number of predictors left available to split on. This can
% be less than $p$ if certain predictors do not have two or more unique values once the data reaches the $\eta$th node. For example, this
% regularly occurs if a dummy variable was split on in some node higher up in the lineage. $n_{j\cdot\mbox{adj}}(\eta)$ denotes the number of
% _unique_ values left in the $p$th attribute after adjusting for parents' splits.
%
% Transitioning from the new tree back to the original tree involves pruning that node:
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right) = \mathrm{P}\left(\mbox{PRUNE}\right) \mathrm{P}\left(\mbox{selecting $\eta$ to prune from}\right) =  \mathrm{P}\left(\mbox{PRUNE}\right)\frac{1}{w_2^*}, \end{array}$$
%
% where $w_2^*$ denotes the number of second generation internal nodes (nodes with two terminal child nodes) in the new tree. Thus, the full
% transition ratio is:
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{\mathrm{P}\left(\mbox{PRUNE}\right)}{\mathrm{P}\left(\mbox{GROW}\right)} \frac{|\mathcal{G}(\mathcal{T}_{})| ~ p_{\mbox{adj}}(\eta)~ n_{j\cdot\mbox{adj}}(\eta)}{w_2^*}. \end{array}$$
%
% Here $\mathrm{P}\left(\mbox{GROW}\right)$ is the probability of proposing a GROW step at $\mathcal{T}_{}$: a tree that is a single root node
% always proposes GROW, so $\mathrm{P}\left(\mbox{GROW}\right) = 1$ there, and otherwise it is the first element of `mhprobsteps`;
% $\mathrm{P}\left(\mbox{PRUNE}\right)$ is the second element. Note that when no terminal node is growable, the step is automatically
% rejected.
%
% *Likelihood Ratio*
%
% To calculate the likelihood, the tree structure determines which responses fall into which of the $b$ terminal nodes. Thus,
%
% $$\begin{array}{rcl} \mathrm{P}\left(R_1, \ldots, R_n~|~\mathcal{T}_{}, \sigma^2\right) = \prod_{\ell=1}^{b} \mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right), \end{array}$$
%
% where each term on the right hand side is the probability of responses in one of the $b$ terminal nodes, which are independent by
% assumption. The $R_\ell$'s denote the data in the $\ell$th terminal node and where $n_\ell$ denotes how many observations are in each
% terminal node and $n = \sum_{\ell=1}^b n_\ell$.
%
% We now find an analytic expression for the node likelihood term. Remember, if the mean in each terminal node, which we denote $\mu_\ell$,
% was known, then we would have $R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}\,|\, \mu_\ell \sigma^2~~{\buildrel \mbox{iid} \over \sim}~$
% $\mathcal{N}\left(\mu_\ell,\,\sigma^2\right)$. BART requires $\mu_\ell$ to be integrated out, allowing the Gibbs sampler in Equation (3) to
% avoid dealing with jumping between continuous spaces of varying dimensions (Chipman, George, and McCulloch 2010, 275). Recall that one of
% the BART model assumptions is a prior on the average value of $\mu \sim \mathcal{N}\left(0,\,\sigma^2_\mu\right)$ and thus,
%
% $$\begin{array}{rcl} \mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) = \int_\mathrm{R}\mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\mu_\ell, \sigma^2\right) \mathrm{P}\left(\mu_\ell; \sigma^2_\mu\right) d\mu_\ell, \end{array}$$
%
% which can be shown via completion of the square or convolution to be
%
% $$\begin{array}{rcl} \mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) &=& \frac{1}{\left(2\pi\sigma^2\right)^{n_\ell / 2}} \sqrt{ \frac{\sigma^2}{\sigma^2+ n_\ell \sigma^2_\mu}}  \times \\ && \mbox{exp}\left(-\frac{1}{2\sigma^2} \left(\sum_{i=1}^{n_\ell} \left(R_{\ell_i} - \bar{R}_\ell\right)^2 - \frac{\bar{R}_\ell^2 n_\ell^2}{n_\ell + \frac{\sigma^2}{\sigma^2_\mu}}+ n_\ell \bar{R}_\ell^2\right)\right), \nonumber \end{array} \qquad (10)$$
%
% where $\bar{R}_\ell$ denotes the mean response in the node and $R_{\ell_i}$ denotes the observations $i=1\ldots n_\ell$ in the node.
%
% Since the likelihoods are solely determined by the terminal nodes, the proposal tree differs from the original tree by only the selected
% node to be grown, denoted by $\ell$, which becomes two children after the GROW step denoted by $\ell_L$ and $\ell_R$. Hence, the likelihood
% ratio becomes:
%
% $$\begin{array}{rcl} && \frac{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{}, \sigma^2\right)} = \frac{\mathrm{P}\left(R_{\ell_{L,1}}, \ldots, R_{\ell_{L, n_{\ell,L}}}~|~\sigma^2\right) \mathrm{P}\left(R_{\ell_{R,1}}, \ldots, R_{R,\ell_{n_{\ell,R}}}~|~\sigma^2\right)}{\mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right)}. \end{array} \qquad (11)$$
%
% Plugging Equation (10) into Equation (11) three times yields the ratio for the GROW step:
%
% $$\begin{array}{rcl} \sqrt{\frac{\sigma^2\left(\sigma^2+ n_\ell \sigma^2_\mu\right)}{\left(\sigma^2+ n_{\ell_L} \sigma^2_\mu\right)\left(\sigma^2+ n_{\ell_R} \sigma^2_\mu\right)}}~~\mbox{exp}\left(\frac{\sigma^2_\mu}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{\ell_L}} R_{\ell_L, i}\right)^2}{\sigma^2+ n_{\ell_L}\sigma^2_\mu} + \frac{\left(\sum_{i=1}^{n_{\ell_R}} R_{\ell_R, i}\right)^2}{\sigma^2+ n_{\ell_R}\sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell}} R_{\ell, i}\right)^2}{\sigma^2+ n_\ell \sigma^2_\mu}\right)\right), \end{array}$$
%
% where $n_{\ell_L}$ and $n_{\ell_R}$ denote the number of data points in the newly grown left and right child nodes.
%
% *Tree Structure Ratio*
%
% In Section _Priors and Likelihood_ we discussed the prior on the tree structure (where the splits occur) as well as the tree rules. For the
% entire tree,
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{}\right) &=& \prod_{\eta \in H_{\mbox{terminals}}} \left(1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta\right)\right)^{g(\eta)}  \prod_{\eta \in H_{\mbox{internals}}} \mathrm{P}_{\mbox{SPLIT}}\left(\eta\right) \prod_{\eta \in H_{\mbox{internals}}} \mathrm{P}_{\mbox{RULE}}\left(\eta\right), \end{array}$$
%
% where $H_{\mbox{terminals}}$ denotes the set of terminal nodes and $H_{\mbox{internals}}$ denotes the internal nodes. A terminal node that
% is not growable cannot split, so it splits with probability zero and contributes the factor 1 (Chipman, George, and McCulloch 2010). This
% $\mathrm{P}\left(\mathcal{T}_{}\right)$ is the distribution of the trees grown by splitting each node with probability
% $\mathrm{P}_{\mbox{SPLIT}}\left(\eta\right)$ if it can be split.
%
% Recall that the probability of splitting on a given node $\eta$ is $\mathrm{P}_{\mbox{SPLIT}}\left(\eta\right) = \alpha / \left(1 +
% d_\eta\right)^{\beta}$. The probability is controlled by two hyperparameters, $\alpha$ and $\beta$, and $d_\eta$ is the depth (number of
% parent generations) of node $\eta$. When assigning a rule, recall that BART picks from all available attributes and then from all available
% unique split points. Using the notation from the transition ratio section, $\mathrm{P}_{\mbox{RULE}}\left(\eta\right) = 1 /
% p_{\mbox{adj}}(\eta)\times 1 / n_{j\cdot\mbox{adj}}(\eta)$.
%
% Once again, the original tree features a node $\eta$ that was selected to be grown. The proposal tree differs with two child nodes denoted
% $\eta_L$ and $\eta_R$. We can now form the ratio:
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathcal{T}_{*}\right)}{\mathrm{P}\left(\mathcal{T}_{}\right)} &=& \frac{\left(1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta_L\right)\right)^{g(\eta_L)} \left(1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta_R\right)\right)^{g(\eta_R)} \mathrm{P}_{\mbox{SPLIT}}\left(\eta\right) \mathrm{P}_{\mbox{RULE}}\left(\eta\right)}{\left(1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta\right)\right)}\\ &=& \frac{\left(1 - \frac{\alpha}{\left(2 + d_{\eta}\right)^{\beta}}\right)^{g(\eta_L) + g(\eta_R)} \frac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}} \frac{1}{p_{\mbox{adj}}(\eta)}\frac{1}{n_{j\cdot\mbox{adj}}(\eta)}}{1 -\frac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}}, \end{array}$$
%
% using that the grown node $\eta$ is growable and that the depth of the grown nodes is the depth of the parent node incremented by one
% ($d_{\eta_L} = d_{\eta_R} = d_{\eta} + 1$). When both child nodes are growable, some algebra gives the closed form
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathcal{T}_{*}\right)}{\mathrm{P}\left(\mathcal{T}_{}\right)} &=& \alpha \frac{\left(1 - \frac{\alpha}{\left(2 + d_\eta\right)^{\beta}}\right)^2}{\left(\left(1+d_\eta\right)^{\beta} - \alpha\right) p_{\mbox{adj}}(\eta)n_{j\cdot\mbox{adj}}(\eta)}. \end{array}$$
%
% Versions before 1.4.5 used $b$, the number of all terminal nodes, in the transition ratio (and $b - 1$ in the prune step below), omitted
% $\mathrm{P}\left(\mbox{PRUNE}\right) / \mathrm{P}\left(\mbox{GROW}\right)$ (which matters at a single root node and when the two
% probabilities differ), and gave every terminal node the factor $1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta\right)$, also one that cannot be
% split, using the closed form above for every grow step. That sampler targeted a slightly different distribution over trees; the difference
% matters most when trees have terminal nodes that cannot be split, e.g., with one observation.

%% Prune Proposal
% A prune proposal is the "opposite" of a grow proposal. Prune selects a singly internal node (a node whose children are both terminal) and
% removes both of its children. Thus, each ratio will be approximately the inverse of the ratios found in the previous section concerning the
% grow proposal. Note also that prune steps are not considered in trees that consist of a single root node.
%
% *Transition Ratio*
%
% We begin with transitioning from the original tree to the proposal tree:
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) = \mathrm{P}\left(\mbox{PRUNE}\right) \mathrm{P}\left(\mbox{selecting $\eta$ to prune from}\right) =  \mathrm{P}\left(\mbox{PRUNE}\right)\frac{1}{w_2}, \end{array}$$
%
% where $w_2$ denotes the number of singly internal parent nodes which have two terminal children (thus no grandchildren). To transition in
% the opposite direction, we are obligated to grow from node $\eta$. This is similar to Equation (9) with the growable terminal nodes of the
% pruned tree: those of the original tree less the child nodes of $\eta$ that are growable, plus $\eta$ itself, which is growable since it has
% a valid split rule, i.e., $|\mathcal{G}(\mathcal{T}_{*})| = |\mathcal{G}(\mathcal{T}_{})| - g(\eta_L) - g(\eta_R) + 1$:
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right) &=&  \mathrm{P}\left(\mbox{GROW}\right) \frac{1}{|\mathcal{G}(\mathcal{T}_{*})|} \frac{1}{p_{\mbox{adj}}(\eta^*)} \frac{1}{n_{j^*\cdot\mbox{adj}}(\eta^*)}, \end{array}$$
%
% where $\mathrm{P}\left(\mbox{GROW}\right) = 1$ if the pruned tree $\mathcal{T}_{*}$ is a single root node. Thus, the transition ratio is:
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{\mathrm{P}\left(\mbox{GROW}\right)}{\mathrm{P}\left(\mbox{PRUNE}\right)} \frac{w_2 }{|\mathcal{G}(\mathcal{T}_{*})| p_{\mbox{adj}}(\eta^*)n_{j^*\cdot\mbox{adj}}(\eta^*)}. \end{array}$$
%
% *Likelihood Ratio*
%
% This is simply the inverse of the likelihood ratio for the grow proposal:
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{}, \sigma^2\right)} &=&  \sqrt{\frac{\left(\sigma^2+ n_{\ell_L} \sigma^2_\mu\right)\left(\sigma^2+ n_{\ell_R} \sigma^2_\mu\right)}{\sigma^2\left(\sigma^2+ n_\ell \sigma^2_\mu\right)}} \times \\ && \mbox{exp}\left(\frac{\sigma^2_\mu}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{\ell_{~}}} R_{\ell, i}\right)^2}{\sigma^2+ n_\ell \sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell_L}} R_{\ell_L, i}\right)^2}{\sigma^2+ n_{\ell_L}\sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell_R}} R_{\ell_R, i}\right)^2}{\sigma^2+ n_{\ell_R}\sigma^2_\mu}\right)\right). \\ \end{array}$$
%
% *Tree Structure Ratio*
%
% This is also simply the inverse of the tree structure ratio for the grow proposal, with $\eta_L$ and $\eta_R$ the child nodes that are
% pruned:
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathcal{T}_{*}\right)}{\mathrm{P}\left(\mathcal{T}_{}\right)}  &=& \frac{1 -\frac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}}{\left(1 - \frac{\alpha}{\left(2 + d_{\eta}\right)^{\beta}}\right)^{g(\eta_L) + g(\eta_R)} \frac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}} p_{\mbox{adj}}(\eta^*)n_{j^*\cdot\mbox{adj}}(\eta^*), \end{array}$$
%
% which is $\left(\left(1+d_\eta\right)^{\beta} - \alpha\right) p_{\mbox{adj}}(\eta^*)n_{j^*\cdot\mbox{adj}}(\eta^*)/ \alpha\left(1 - \alpha /
% \left(2 + d_\eta\right)^{\beta}\right)^2$ when both child nodes are growable.

%% Change Proposal
% A change proposal involves picking an internal node and changing its rule by picking both a new available predictor to split on and a new
% valid split value among values of the selected predictor. Although this could be implemented for use in any internal node in the tree, for
% simplicity we limit our implementation to singly internal nodes: those that have two terminal child nodes. (In _bartMachine_ $\geq 2.0$,
% `changeanynode = TRUE` lifts this limit; see the end of this section.)
%
% *Transition Ratio*
%
% The transition to a proposal tree is below:
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) &=& \mathrm{P}\left(\mbox{CHANGE}\right) \mathrm{P}\left(\mbox{selecting node $\eta$ to change}\right) \times \\ && \mathrm{P}\left(\mbox{selecting the new attribute to split on}\right) \times \\ && \mathrm{P}\left(\mbox{selecting the new value to split on}\right). \end{array}$$
%
% When calculating the ratio, the first three terms are shared in both numerator and denominator. The probability of selecting the new value
% to split on will differ as different split features have different numbers of unique values available. Thus we are left with
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{n_{j^*\cdot\mbox{adj}}(\eta^*)}{n_{j\cdot\mbox{adj}}(\eta)}, \end{array}$$
%
% where $n_{j^*\cdot\mbox{adj}}(\eta^*)$ is the number of split values available under the proposal tree's splitting rule and
% $n_{j\cdot\mbox{adj}}(\eta)$ is the number of split values available under the original tree's splitting rule.
%
% *Likelihood Ratio*
%
% The proposal tree differs from the original tree only in the two child nodes of the selected change node. These two terminal nodes have the
% unexplained responses apportioned differently. Denote $R_{1\cdot}$ as the residuals of the first child node and $R_{2\cdot}$ as the
% unexplained responses in the second child node. Thus we begin with:
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{}, \sigma^2\right)} &=& \frac{\mathrm{P}\left(R_{1^*,1}, \ldots, R_{1^*, n_{1^*}}~|~\sigma^2\right)\mathrm{P}\left(R_{2^*,1}, \ldots, R_{2^*, n_{2^*}}~|~\sigma^2\right)}{\mathrm{P}\left(R_{1,1}, \ldots, R_{1, n_{1}}~|~\sigma^2\right)\mathrm{P}\left(R_{2,1}, \ldots, R_{2, n_{2}}~|~\sigma^2\right)}, \end{array}$$
%
% where the responses denoted with an asterisk are the responses in the proposal tree's child nodes.
%
% Substituting Equation (10) four times and using some algebra, the following expression is obtained for the ratio:
%
% $$\begin{array}{rcl} && \sqrt{\frac{\left(\frac{\sigma^2}{\sigma^2_\mu} + n_1\right) \left(\frac{\sigma^2}{\sigma^2_\mu} + n_2\right)}{\left(\frac{\sigma^2}{\sigma^2_\mu} + n_1^*\right) \left(\frac{\sigma^2}{\sigma^2_\mu} + n_2^*\right)}} \times \\ &&  \mbox{exp}\left(\frac{1}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{1^*}} R_{1^*, i}\right)^2}{n_{1^*}+ \frac{\sigma^2}{\sigma^2_\mu}} + \frac{\left(\sum_{i=1}^{n_{2^*}} R_{2^*, i}\right)^2}{n_{2^*}+ \frac{\sigma^2}{\sigma^2_\mu}} - \frac{\left(\sum_{i=1}^{n_{1}} R_{1, i}\right)^2}{n_{1}+ \frac{\sigma^2}{\sigma^2_\mu}} - \frac{\left(\sum_{i=1}^{n_{2}} R_{2, i}\right)^2}{n_{2}+ \frac{\sigma^2}{\sigma^2_\mu}}\right)\right), \end{array}$$
%
% which simplifies to
%
% $$\begin{array}{rcl} \mbox{exp}\left(\frac{1}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{1^*}} R_{1^*, i}\right)^2 - \left(\sum_{i=1}^{n_{1^*}} R_{1, i}\right)^2}{n_{1}+ \frac{\sigma^2}{\sigma^2_\mu}} + \frac{\left(\sum_{i=1}^{n_{1^*}} R_{2^*, i}\right)^2 - \left(\sum_{i=1}^{n_{1^*}} R_{2, i}\right)^2}{n_{2}+ \frac{\sigma^2}{\sigma^2_\mu}}\right)\right), \end{array}$$
%
% if the number of responses in the children do not change in the proposal ($n_1 = n_1^*$ and $n_2 = n_2^*$).
%
% *Tree Structure Ratio*
%
% The proposal tree has the same structure as the original tree. Thus we only need to take into account the changed node's children:
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathcal{T}_{*}\right)}{\mathrm{P}\left(\mathcal{T}_{}\right)} = \frac{\left(1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta_{1^*}\right)\right)^{g(\eta_{1^*})} \left(1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta_{2^*}\right)\right)^{g(\eta_{2^*})} \mathrm{P}_{\mbox{SPLIT}}\left(\eta_*\right) \mathrm{P}_{\mbox{RULE}}\left(\eta_*\right)}{\left(1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta_1\right)\right)^{g(\eta_1)} \left(1 - \mathrm{P}_{\mbox{SPLIT}}\left(\eta_2\right)\right)^{g(\eta_2)} \mathrm{P}_{\mbox{SPLIT}}\left(\eta\right) \mathrm{P}_{\mbox{RULE}}\left(\eta\right)}. \end{array}$$
%
% The probability of splits remains the same because the child nodes are at the same depths ($d_\eta + 1$). The probability of selecting the
% new value to split on will differ as different split features have different numbers of unique values available, and the new rule can change
% whether a child node is growable. We are left with
%
% $$\begin{array}{rcl} \frac{\mathrm{P}\left(\mathcal{T}_{*}\right)}{\mathrm{P}\left(\mathcal{T}_{}\right)} = \frac{n_{j\cdot\mbox{adj}}(\eta)}{n_{j^*\cdot\mbox{adj}}(\eta^*)} \left(1 - \frac{\alpha}{\left(2 + d_\eta\right)^{\beta}}\right)^{g(\eta_{1^*}) + g(\eta_{2^*}) - g(\eta_1) - g(\eta_2)}. \end{array}$$
%
% The first factor is the inverse of the transition ratio. Hence, for the change step, the Metropolis-Hastings ratio $r$ is the likelihood
% ratio times the second factor, which is 1 unless the change makes a child node growable or not growable (versions before 1.4.5 used the
% likelihood ratio alone).
%
% *Changing Any Internal Node*
%
% With `changeanynode = TRUE` the node is picked among all internal nodes. Its new rule sends other observations to the two sides, so the
% split values that are available to the nodes below it change as well, and their rules must be carried over to their new observations. For
% the observations that a node had, every split value from its own up to just below the next larger value gives the same rule. We draw a value
% $u$ uniformly among the $g$ training values of the predictor in that stretch, and give the node the largest value of its new observations
% that is at most $u$. The reverse proposal with the same $u$ restores the old rule, because $u$ also lies in the corresponding stretch of the
% new one, which has $g^*$ training values. Each node carried over thus contributes the factor $g / g^*$ to the transition ratio. If one of
% them cannot be given a rule, the proposal is rejected. The likelihood and tree structure ratios are products over the whole subtree. On
% eight data sets this proposal made no difference with ten to 100 predictors; with 1,000 predictors and more change proposals (`mhprobsteps =
% c(0.15, 0.15, 0.7)`) it lowered the RMSE by about 4%. It takes up to a third more time.

%% References
% Albert, J H, and S Chib. 1993. "Bayesian Analysis of Binary and Polychotomous Response Data." _Journal of the American Statistical
% Association_ 88 (422): 669--79. <https://doi.org/10.1080/01621459.1993.10476321>.
%
% Chipman, H A, E I George, and R E McCulloch. 2010. "BART: Bayesian Additive Regressive Trees." _The Annals of Applied Statistics_ 4 (1):
% 266--98. <https://doi.org/10.1214/09-aoas285>.
%
% Gelman, A, J B Carlin, H S Stern, and D B Rubin. 2004. _Bayesian Data Analysis_. 2nd ed. Chapman & Hall / CRC.
%
% Geman, S, and D Geman. 1984. "Stochastic Relaxation, Gibbs Distributions, and the Bayesian Restoration of Images." _IEEE Transaction on
% Pattern Analysis and Machine Intelligence_ 6: 721--41. <https://doi.org/10.1109/tpami.1984.4767596>.
%
% Hastie, T, and R Tibshirani. 2000. "Bayesian Backfitting." _Statistical Science_ 15 (3): 196--213. <https://doi.org/10.1214/ss/1009212815>.
%
% Hastings, W K. 1970. "Monte Carlo Sampling Methods Using Markov Chains and Their Applications." _Biometrika_ 57 (1): 97--109.
% <https://doi.org/10.2307/2334940>.
%
% Kindo, B P, H Wang, and E A Peña. 2016. "Multinomial Probit Bayesian Additive Regression Trees." _Stat_ 5 (1): 119--31.
% <https://doi.org/10.1002/sta4.110>.
%
% Linero, A R. 2018. "Bayesian Regression Trees for High-Dimensional Prediction and Variable Selection." _Journal of the American Statistical
% Association_ 113 (522): 626--36. <https://doi.org/10.1080/01621459.2016.1264957>.
%
% Pratola, M T, H A Chipman, D Higdon, R E McCulloch, and W Rust. 2013. "Parallel Bayesian Additive Regression Trees." University of Chicago.
%
% [^1]: In the original formulation, Chipman, George, and McCulloch (2010) include an additional alteration called SWAP. Due to the complexity
% of the bookkeeping associated with this alteration, we do not implement it.
% END THEORY appendix
