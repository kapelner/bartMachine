%% bartmachine: the vignette in MATLAB and Octave
% This script is the counterpart, for the MATLAB and Octave toolbox |bartmachine|, of the vignette of the R package bartMachine (Kapelner and
% Bleich 2016, _Journal of Statistical Software_ 70(4), <https://doi.org/10.18637/jss.v070.i04>, brought up to date for version 2.3.0). It has
% the same sections, data, settings and seeds, with MATLAB code. The engine is the same C++ code in both languages, so every number below equals
% the number that R's vignette prints: |doc/check_vignette.py| runs this script in Octave and compares them. Where the toolbox lacks a function of
% R's, the text says so.
%
% It is a script in publishing markup: with the folder that holds |+bartmachine| on the path, |publish('Vignette.m')| in MATLAB, run from the
% folder |doc|, runs it and makes a page with its output and figures; Octave runs it with |run('Vignette.m')|. The small functions that it uses
% besides the toolbox (to read the CSV files, to summarize a model as R's |print| does, and the like) are in |doc/private|.
%
% Copyright (c) 2014 Adam Kapelner and Justin Bleich, MIT license.

%% Introduction
% Ensemble-of-trees methods such as random forests and stochastic gradient boosting are popular choices for forecasting in regression and
% classification. Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) depart from them in that they rest on a Bayesian
% probability model rather than a pure algorithm. bartMachine implements BART in C++, with many features for data analysis: credible and
% prediction intervals, convergence diagnostics, variable importance and permutation tests, interaction detection, variable selection (Bleich et
% al. 2014), informed priors on covariates, missing data (Kapelner and Bleich 2015), and models that can be saved and read in every language of
% the package.
%
% The toolbox puts that engine behind MATLAB functions, and runs in GNU Octave too. Data are numeric matrices, tables (MATLAB) or structs with a
% field per column; columns of texts (cellstr, string, categorical) are factors. No other toolbox is needed.
%
% Put the folder that holds |+bartmachine| on the path, and compile the MEX file once with |make|, which needs a C++17 compiler. In a checkout of
% the repository the engine's sources are copied first: |python3 bindings/vendor.py matlab/engine|.
%
%   addpath('/path/to/bartMachine/matlab')
%   make
%
% To cite the toolbox or this vignette, please cite the article above.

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
% $$\begin{array}{rcl} \mathbf{Y}= f(\mathbf{X}) + \mathbf{\mathcal{E}}\approx \mathcal{T}_{1}^{\mathcal{M}}(\mathbf{X}) + \mathcal{T}_{2}^{\mathcal{M}}(\mathbf{X}) + \ldots + \mathcal{T}_{m}^{\mathcal{M}}(\mathbf{X}) + \mathbf{\mathcal{E}}, \quad\quad \mathbf{\mathcal{E}}\sim \mathcal{N}_{n}\left(\mathbf{0},\,\sigma^2\mathbf{I}_n\right), \end{array} \qquad (3)$$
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
% variable being selected a priori. See Section _Informed Prior Information on Covariates_ on the covariate prior feature for further details.
% Additionally, note that "structural zeroes," variables that do not have any valid split values, are assigned probability zero in the
% implementation (see Appendix _Grow Proposal_ for details). Once the splitting variable is chosen, the splitting value is chosen from the
% multiset (the non-unique set) of available values at the node via the discrete uniform distribution.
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
% $$\begin{array}{rcl} \mathbf{R}_{-j} := \mathbf{y}- \sum_{t \neq j} \mathcal{T}_{t}^{\mathcal{M}}(\mathbf{X}). \end{array} \qquad (4)$$
%
% The sampler,
%
% $$\begin{array}{rcl} 1: && \mathcal{T}_{1} ~|~ \mathbf{R}_{-1}, \sigma^2\\ \nonumber 2: && \mathcal{M}_1 ~|~ \mathcal{T}_{1}, \mathbf{R}_{-1}, \sigma^2\\ \nonumber 3: && \mathcal{T}_{2} ~|~ \mathbf{R}_{-2}, \sigma^2\\ \nonumber 4: && \mathcal{M}_2 ~|~ \mathcal{T}_{2}, \mathbf{R}_{-2}, \sigma^2\\  \nonumber \vdots &&  \\\nonumber 2m -1: && \mathcal{T}_{m} ~|~ \mathbf{R}_{-m}, \sigma^2\\\nonumber 2m: && \mathcal{M}_m ~|~ \mathcal{T}_{m}, \mathbf{R}_{-m}, \sigma^2\\ \nonumber 2m + 1: && ~\,\sigma^2~|~ \mathcal{T}_{1}, \mathcal{M}_1, \ldots, \mathcal{T}_{m}, \mathcal{M}_m, \mathbf{\mathcal{E}}, \nonumber \end{array} \qquad (5)$$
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
% 2m$ in Equation set (5)). Due to the normal-inverse-gamma conjugacy, the posterior of $\sigma^2$ is inverse gamma as well (line $2m+1$ in
% Equation set (5)). The complete expressions for these posteriors can be found in Gelman et al. (2004).
%
% Lines $1,~3,\ldots,~2m-1$ in Equation set (5) rely on Metropolis-Hastings draws from the posterior of the tree distributions. These involve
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
% of the posterior values. Additional features of the posterior distribution will be discussed in Section _sec:regression_features_.

%% BART for Classification
% BART can easily be modified to handle classification problems for categorical response variables. In Chipman, George, and McCulloch (2010),
% only binary outcomes were explored but recent work has extended BART to the multiclass problem (Kindo, Wang, and Peña 2016). Our
% implementation handles binary classification and we plan to implement multiclass outcomes in a future release.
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
% Next, $\mathbf{Z}$ is used as the response vector instead of $\mathbf{y}$ in all steps of Equation (5).
%
% Upon obtaining a sufficient number of samples from the posterior, inferences can be made using the posterior distribution of conditional
% probabilities and classification can be undertaken by applying a threshold to the averages (or another summary) of these posterior
% probabilities. The relevant classification features of _bartMachine_ are discussed in Section _sec:classification_features_.
% END THEORY overview

%% Speed, threads and chains
% The engine is parallelized with OpenMP: a model's Gibbs chains run on separate threads, and so do the blocks of records of predictions and
% intervals, and the many models of cross-validation, the permutation tests and variable selection. Each chain draws |NumSamples / NumChains|
% (rounded up) posterior samples after its own burn-in of |NumBurnIn| iterations; the samples of all chains are pooled.
%
% In R, the number of cores is set once for the session (|set_bart_machine_num_cores(4)|), and a model built without |num_chains| gets one
% chain per core. In MATLAB every call that computes takes |'NumThreads'| (by default as many as there are processors), and the number of chains
% is an option of the model, |'NumChains'|. *The number of threads never changes a result; the number of chains does.* R's vignette runs on 4
% cores, so every model below that R builds with its default number of chains is built here with |'NumChains', 4|, and the models that R's
% functions build with one chain (the fold models of cross-validation for regression, and the models on permuted responses for variable
% selection) get |'NumChains', 1|. With a |'Seed'| and |'NumChains'|, a model is the same on every machine, for any number of threads, and in
% every language.
%
% Ctrl+C stops every long call, and a |'Progress'| function can report on it or stop it. A model is a handle object; |delete(model)| frees it.

%% Features for regression: computing parameters
% The data of R's vignette are in the repository as CSV files (|bindings/vignette/data|), written by R with 17 significant digits so that every
% language reads the same numbers. The automobile data (from the UCI Machine Learning Repository, $n = 201$, first explored by Kibler et al.
% 1989) has 25 features and the log price of each car; we drop the rows with missing values for now (41 rows, retained later). R drops the levels
% of a factor that no remaining row has; the toolbox takes the levels from the values, so the remaining rows have only theirs. |readCsv| makes a
% struct with a field per column: numbers, or a cellstr for a column of texts.

DATA = fullfile('..', '..', 'bindings', 'vignette', 'data');   % from matlab/doc
global VIGNETTE_NUMBERS
VIGNETTE_NUMBERS = struct();   % the numbers that check_vignette.py compares with R's: check(line of R's block, name, values)
automobile = completeRows(readCsv(fullfile(DATA, 'automobile.csv')));
[X, y] = withoutField(automobile, 'log_price');
fprintf('toolbox %s, engine %s; %d cars, %d columns\n', bartmachine.version(), bartmachine.engineVersion(), numel(y), numel(fieldnames(X)));

%% Model building
% The default hyperparameters follow Chipman et al. (2010): $m = 50$ trees, $\alpha = 0.95$, $\beta = 2$, $k = 2$, $q = 0.9$, $\nu = 3$, the
% GROW / PRUNE / CHANGE steps with probabilities 28% / 28% / 44%, 250 burn-in iterations and 1,000 posterior samples.
% |bartmachine.defaultOptions()| lists them all.

bart_machine = bartmachine.fit(X, y, 'Seed', 1, 'NumChains', 4);
disp(bart_machine)

%%
% R's |print| of a model summarizes it; |summarizeRegression| puts the toolbox's parts together as R does: the estimate of $\sigma^2$ by ordinary
% least squares that sets the prior of $\sigma^2$ (computed with |pinv|, as the engine computes it: the variance of the residuals with divisor
% $n - 1$), the average of the $\sigma^2$ draws, their split $\hat{R}$ over the chains (|convergence|), the errors in sample, and two tests of the
% residuals. The toolbox has no Shapiro-Wilk test, but the QQ plot of |plotErrorAssumptions| has its $p$ value in its title, to three decimals
% (R prints five); the $t$-test of zero mean is computed with |betainc|.

summarizeRegression(bart_machine, X, y, 599);

%%
% The model has 41 features, as in R: the numeric columns and one indicator per level of each factor. The split $\hat{R}$ above 1.01 says that
% the chains disagree (see "Multiple chains and convergence diagnostics" below). Normality of the residuals is rejected at the 5% level; the next
% sections look at it more closely, for a better model.
%
% Out-of-sample statistics come from $k$-fold cross-validation. |bartmachine.crossValidate| returns the out-of-fold predictions of every point of
% a grid of hyperparameters (here one point, the defaults), for a comparison by any loss. As R's |k_fold_cv|, it draws the folds from the seed;
% for a regression R builds the fold models with one chain, so we give |'NumChains', 1|.

cv = bartmachine.crossValidate(X, y, struct(), 'NumFolds', 10, 'Seed', 1, 'NumChains', 1);
oos = errorsOf(y, cv.Predictions(:, 1));
fprintf('%.6f ', cv.Predictions(1:7, 1)); fprintf('...\n');
fprintf('L1_err %.7g, L2_err %.7g, rmse %.7g, PseudoRsq %.7g\n', oos.L1_err, oos.L2_err, oos.rmse, oos.PseudoRsq);
check(651, 'y_hat', cv.Predictions(:, 1)); check(651, 'L1_err', oos.L1_err); check(651, 'L2_err', oos.L2_err);
check(651, 'rmse', oos.rmse); check(651, 'PseudoRsq', oos.PseudoRsq);

%%
% The pseudo-$R^2$ is lower out of sample than in sample, so the model overfits slightly (the training sets of cross-validation are also 10%
% smaller). Folds can also be given, as |'Folds'| (the fold of every row).
%
% How the number of trees $m$ affects the out-of-sample error is shown by |bartmachine.rmseByNumTrees|, which builds models with each number of
% trees on random splits of the data. R's figure was made with 200 replicates and up to 5,000 trees, which takes about an hour; below are the
% toolbox's defaults (up to 200 trees, 4 replicates), with R's settings for these models.

rmses = bartmachine.rmseByNumTrees(X, y, [], 'Seed', 1, 'NumChains', 4);
bartmachine.plot(rmses);

%%
% The error falls quickly up to about $m = 50$ and only slowly after that, which is why 50 is the default.
%
% Other hyperparameters may help. R's |bartMachineCV| builds the model with the lowest out-of-fold RMSE (5 folds) over a grid that crosses
% $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$. The toolbox has no such function, but
% |crossValidate| does the work: a grid can be a struct array of points, which pairs $\nu$ with $q$, and the winner is then fitted with
% |bartmachine.fit| (|cvModel| in |doc/private| does both). As in R, the folds come from the seed, the fold models of a regression have one chain,
% and settings that differ only in $(\nu, q)$ share one model per fold whose draws are reweighted. The points are in R's order (the number of
% trees varying fastest), so that ties go the same way.

[bart_machine_cv, best, cvStats] = cvModel(X, y);
fprintf('the winner: k = %g, nu = %g, q = %g, m = %d\n', best.K, best.Nu, best.Q, best.NumTrees);
check(737, 'k', best.K); check(737, 'nu', best.Nu); check(737, 'q', best.Q); check(737, 'num_trees', best.NumTrees);

%%
% The cross-validated model has more trees. Its in-sample errors are lower than those of the default model, and its out-of-sample errors are
% slightly lower (this slightly favors it, as its hyperparameters were chosen on the same data):

cv = bartmachine.crossValidate(X, y, struct(), 'NumFolds', 10, 'Seed', 1, 'NumChains', 1, 'K', 2, 'Nu', 3, 'Q', 0.99, 'NumTrees', 200);
oos = errorsOf(y, cv.Predictions(:, 1));
fprintf('L1_err %.7g, L2_err %.7g, rmse %.7g, PseudoRsq %.7g\n', oos.L1_err, oos.L2_err, oos.rmse, oos.PseudoRsq);
check(761, 'L1_err', oos.L1_err); check(761, 'L2_err', oos.L2_err); check(761, 'rmse', oos.rmse); check(761, 'PseudoRsq', oos.PseudoRsq);

%%
% The hyperparameter $\alpha$ of the tree prior can be cross-validated too. Here we add the value 0.5, which favors smaller trees; the lowest
% out-of-fold RMSE at each value of $\alpha$ (the columns of |cvStats| are $k$, $\nu$, $q$, $m$, $\alpha$ and the RMSE):

[~, ~, cvStatsAlpha] = cvModel(X, y, [0.5 0.95]);
minima = [min(cvStatsAlpha(cvStatsAlpha(:, 5) == 0.5, 6)), min(cvStatsAlpha(cvStatsAlpha(:, 5) == 0.95, 6))];
fprintf('alpha 0.5: %.7f   alpha 0.95: %.7f\n', minima);
check(776, 'min_oos_error', minima);

%%
% The default wins on these data. Each additional value multiplies the number of models built (here 36 points instead of 18). R's
% |bartMachineCV| can also search ranges of hyperparameters at random, by successive halving or by Bayesian optimization (|search|); the toolbox
% has only the grid. The options |'SampleK'|, which draws $k$ along with the trees (by default for classification only), and the others of R's version 2.3.0 are options of |fit|.
%
% Predictions are made with |predict|. Below are those for the first seven observations.

yHat = predict(bart_machine_cv, rowsOf(X, 1:7));
fprintf('%.6f ', yHat); fprintf('\n');
check(828, 'y_hat', yHat);

%% Assumption checking
% The mean-centeredness of the noise is the $t$-test of the summary above. Normality and heteroskedasticity are assessed by a QQ plot and a plot
% of the residuals against the fitted values (R's |check_bart_error_assumptions|); the title of the QQ plot has the $p$ value of the Shapiro-Wilk
% test.

plotErrorAssumptions(bart_machine_cv, X, y);

%%
% The Shapiro-Wilk test just does not reject normality at the 5% level ($p = 0.06$); the QQ plot shows a mild departure, mostly in the lower
% tail, and the residual plot shows little evidence of heteroskedasticity.
%
% R's |linearity_test| checks an assumption of the _linear_ model: it fits a linear model, builds a BART model on its residuals and runs the
% omnibus test of "Variable effects" on that model; if the residuals can be predicted from the predictors, the relationship is not linear. Here
% it is two calls: the residuals of least squares on the model's features, and |bartmachine.permutationTest| without |'Columns'|, which permutes
% the response. (R computes the residuals in its engine; |pinv| can differ from them in the last digits, which here changes no number that is
% shown.)

residuals = olsResiduals(bart_machine, X, y);
linearity = bartmachine.permutationTest(X, residuals, 'NumPermutations', 100, 'Seed', 1, 'NumChains', 4);
fprintf('p value: %.8f\n', linearity.PValue);
check(891, 'pval', linearity.PValue);

%%
% None of the 100 models built on permuted residuals predicted them as well as the model of the actual residuals, which gives the smallest $p$
% value possible with 100 permutations, $1/101$. So a linear model misses part of the relationship between the features and the log price.
%
% BART also requires convergence of its Gibbs sampler, which can be inspected visually:

plotConvergenceDiagnostics(bart_machine_cv);

%%
% Top left: $\sigma^2$ by iteration, the burn-in of the first chain and then the post-burn-in iterations of the four chains, with their average
% and a 95% band. Top right: the share of accepted Metropolis-Hastings proposals across the trees, by iteration. Bottom: the average number of
% nodes and the average depth of the trees, by iteration. Each plot seems to show a stationary process.

%% Multiple chains and convergence diagnostics
% The option |'NumChains'| sets the number of chains. Each has its own burn-in of |'NumBurnIn'| iterations and draws |NumSamples / NumChains|
% (rounded up) samples, which are pooled. With |'DispersedStarts', true|, each chain starts from trees drawn from the prior instead of from
% stumps. When the training set is large, several chains with fewer draws each are preferable to one long chain (Tan, Brooks and Roy 2024).
%
% We illustrate with the Friedman function of "Informed prior information on covariates" below, with $n = 500$ and $p = 10$ predictors, five of
% which are noise. R draws the data with its own random numbers (|set.seed(12)|), which no other language has, so they are read from the file
% that R wrote.

[X_fr, y_fr] = withoutField(readCsv(fullfile(DATA, 'friedman_chains.csv')), 'y');
bart_machine_fr = bartmachine.fit(X_fr, y_fr, 'NumChains', 4, 'DispersedStarts', true, 'Seed', 1);
c = convergence(bart_machine_fr);
fprintf('4 chains of %d post burn-in draws each\nsigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f\n', bart_machine_fr.NumSamples / 4, ...
        c.Rhat, c.EssBulk, c.EssTail);
check(972, 'sigsq_rhat', c.Rhat); check(972, 'sigsq_ess_bulk', c.EssBulk); check(972, 'sigsq_ess_tail', c.EssTail);

%%
% |convergence| gives the rank-normalized split $\hat{R}$ and the bulk and tail effective sample sizes (ESS) of Vehtari et al. (2021) for the
% draws of $\sigma^2$ (for classification, of the number of leaves). R's |bart_machine_convergence_diagnostics| reports them also for the number of
% leaves and for $f(x)$ at 50 training rows, with Geweke's $z$-scores; the toolbox does not have that function. Here the chains clearly
% disagree: the default 250 burn-in iterations are not enough for chains that start far apart. A longer burn-in and longer chains are the remedy
% when $\hat{R}$ is large. The plot shows the slow descent of $\sigma^2$ in the first chain:

plotConvergenceDiagnostics(bart_machine_fr);

%%
% With |'Thin', k|, a chain runs $k$ Gibbs iterations after burn-in for every draw it keeps, so the same number of draws covers a longer stretch
% of the chain, at about $k$ times the sampling time but the same memory and prediction time:

bart_machine_thin = bartmachine.fit(X_fr, y_fr, 'NumChains', 4, 'DispersedStarts', true, 'Thin', 20, 'Seed', 1);
c = convergence(bart_machine_thin);
fprintf('sigsq: rhat %.2f, ess_bulk %.2f, ess_tail %.2f\n', c.Rhat, c.EssBulk, c.EssTail);
check(1086, 'sigsq', [c.Rhat, c.EssBulk, c.EssTail]);

%%
% $\hat{R}$ fell from 1.17 to 1.11 and the effective sample sizes rose, with the same 1,000 draws. The chains still do not agree fully, so
% thinning does not replace a longer burn-in. With |'NumWarmStart', 5|, the first 5 burn-in iterations draw every tree from the root down (He
% and Hahn 2023), a faster way to a good start.

%% Credible intervals and prediction intervals
% The posterior draws give credible intervals for $f(x)$, the conditional expectation, and, combined with the normal noise, prediction
% intervals for a new response: the posterior predictive distribution is an equal mixture of normal distributions, one per posterior sample,
% and the interval has its quantiles as ends. For the 100th observation of the training data:

ci = credibleIntervals(bart_machine_cv, rowsOf(X, 100), 'Coverage', 0.95);
pi_ = predictionIntervals(bart_machine_cv, rowsOf(X, 100), 'Coverage', 0.95);
fprintf('credible interval   %.2f %.2f\nprediction interval %.2f %.2f\n', ci, pi_);
check(1136, 'ci', ci); check(1144, 'pi', pi_);

%%
% Both return a matrix with a row per observation and its lower and upper ends. The prediction interval is wider, since it includes the noise.
% |posterior| returns the draws of $f(x)$ themselves (rows $\times$ 1,000), from which any posterior summary can be computed.
%
% How often the intervals contain their target can be checked when $f$ is known. We use the model of the Friedman function above and 10,000
% new observations (drawn by R with |set.seed(13)|, read from its file), and plot the first 500:

testData = readCsv(fullfile(DATA, 'friedman_intervals_test.csv'));
[X_test, y_test] = withoutField(testData, 'y');
[X_test, f_test] = withoutField(X_test, 'f');
ci = credibleIntervals(bart_machine_fr, X_test);
pred = predictionIntervals(bart_machine_fr, X_test);
coverage = [mean(ci(:, 1) <= f_test & f_test <= ci(:, 2)), mean(pred(:, 1) <= y_test & y_test <= pred(:, 2))];
fprintf('credible intervals that contain f(x): %.4f\nprediction intervals that contain y: %.4f\n', coverage);
check(1182, 'coverage', coverage(1)); check(1189, 'coverage', coverage(2));

%%

plotYVsYhat(bart_machine_fr, rowsOf(X_test, 1:500), f_test(1:500), 'Intervals', 'credible', 'InSample', false);
plotYVsYhat(bart_machine_fr, rowsOf(X_test, 1:500), y_test(1:500), 'Intervals', 'prediction', 'InSample', false);

%%
% The 95% credible intervals contain the true $f(x)$ for 95.46% of the new observations (the first plot, against the true $f(x)$), and the 95%
% prediction intervals contain the new response for 96.70% (the second, against $y$). Blue dots mark intervals that contain the value on the
% horizontal axis, red crosses those that do not.
%
% *Warning: use several chains for intervals.* With one chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated
% data sets of the Friedman function, 95% intervals from one chain contained the true $f(x)$ only 89% of the time for $n = 250$ and 85% for
% $n = 1{,}000$, against 97% with |'NumChains', 4| and the same total number of draws. Without |'NumChains'| a model has one chain per thread,
% which depends on the machine: give it whenever intervals matter.

%% Variable importance
% The inclusion proportion of a predictor is the share of all splitting rules of the posterior draws that split on it.
% |bartmachine.varImportance| averages them over several models (R's |investigate_var_importance|), with 20 trees each so that the predictors
% compete for the splits, and the options of the model:

modelOptions = {'K', 2, 'Nu', 3, 'Q', 0.99, 'NumChains', 4, 'Seed', 1};   % those of bart_machine_cv, besides its number of trees
importance = bartmachine.varImportance(X, y, 'NumReplicates', 20, modelOptions{:});
bartmachine.plot(importance);

%%
% The segments atop the bars are 95% confidence intervals. Predictors with inclusion proportions of zero have only one value. With
% |'CountTrees', true| (R's |type = "trees"|), the function instead counts, for each predictor, the trees that split on it at least once, so that
% predictors that trees split on repeatedly count for less:

vi = bartmachine.varImportance(X, y, 'CountTrees', true, 'NumReplicates', 5, modelOptions{:});
[shares, order] = sort(vi.Mean, 'descend');   % sort is stable: ties keep the order of the features
for i = 1:5
    fprintf('%-12s %.3f\n', vi.Features{order(i)}, shares(i));
end
check(1312, 'props', shares(1:5)); check(1312, 'names', vi.Features(order(1:5)));

%%
% The counts per posterior draw are |splitCounts| of a model.

%% Variable effects
% Does $x_j$ affect the response, controlling for the other variables? We record the pseudo-$R^2$ of the model, then permute the column $x_j$,
% which destroys any relationship between it and $y$, build a model of the permuted data, and record its "null" pseudo-$R^2$. Repeating this
% gives a null distribution; the $p$ value is the share of the samples, the model's own counted with them, whose pseudo-$R^2$ is at least as
% large: if $b$ of $B$ are, $p = (b + 1) / (B + 1)$ (Phipson and Smyth 2010). For a set of covariates, their rows are permuted together, which
% keeps their collinearity (a factor's indicators are permuted as a unit); permuting $y$ instead tests all covariates at once (the omnibus test).
% The models of the null samples have the settings of the model that is tested, including its number of chains:

top10 = {'width', 'curb_weight', 'city_mpg', 'length', 'horsepower', 'body_style', 'engine_size', 'highway_mpg', 'peak_rpm', 'wheel_base'};
cvOptions = [modelOptions, {'NumTrees', 200}];
tested = {{'width'}, {'body_style'}, top10, {}};
names = {'width', 'body_style', 'the 10 most split-on', 'all covariates'};
pvals = zeros(1, 4);
tests = cell(1, 4);
for i = 1:4
    if isempty(tested{i})
        tests{i} = bartmachine.permutationTest(X, y, cvOptions{:});
    else
        tests{i} = bartmachine.permutationTest(X, y, 'Columns', tested{i}, cvOptions{:});
    end
    pvals(i) = tests{i}.PValue;
    fprintf('%-22s p = %.3f\n', names{i}, pvals(i));
end
check(1415, 'pvals', pvals);

%%

for i = 1:4
    bartmachine.plot(tests{i}, 'Title', names{i});
end

%%
% The bars are the pseudo-$R^2$ of the 100 null samples and the blue line that of the model. |width| has no significant effect ($p = 0.98$),
% even though it is among the most important variables by inclusion proportions: this is an easy prediction problem with many collinear
% predictors, and when |width| is permuted the model recovers its information from |length|, |curb_weight| and the other size-related predictors.
% |body_style| is not significant either ($p = 0.41$). The ten most important variables together have an effect ($p = 0.03$), but not a strong
% one, because the statistic is the _in-sample_ pseudo-$R^2$, and a model of 200 trees fits its training data closely whatever its predictors
% are. A large $p$ value is no proof that a variable is useless. The omnibus test is significant ($p < 0.01$). R's |stop_alpha|, which ends a
% test early, is not in the toolbox.

%% Partial dependence
% The partial dependence function of Friedman (2001), $f_j(x_j) = E_{x_{-j}}[f(x_j, x_{-j})]$, is estimated by the average prediction over the
% training rows when $x_j$ is set to a value in all of them; quantiles of the same average over the posterior draws give credible bands. As R's
% |pd_plot|, we evaluate it at the 5%, 10%, 20%, ..., 90% and 95% quantiles of the predictor (|quantile7| computes R's quantiles):

levels = [0.05 0.1 0.2 0.3 0.4 0.5 0.6 0.7 0.8 0.9 0.95];
plotPartialDependence(bart_machine_cv, X, 'horsepower', unique(quantile7(X.horsepower, levels)));
plotPartialDependence(bart_machine_cv, X, 'stroke', unique(quantile7(X.stroke, levels)));
% the means over the draws, as R's: by the engine, which adds in R's order
prices = exp(bartmachine.internal.reduce(partialDependence(bart_machine_cv, X, 'horsepower', quantile7(X.horsepower, [0.05 0.95])), 2, true))';
fprintf('price at the 5%% and 95%% quantiles of horsepower: %.0f and %.0f\n', round(prices / 10) * 10);
check(1505, 'prices', prices);

%%
% Over most of the range of |horsepower|, the price is predicted to rise by about 2,180 dollars (from 9,390 to 11,580, the exponentials of the
% partial dependence at the 5% and 95% quantiles), all else held constant. |stroke| has a very small, nonlinear effect. |partialDependence|
% returns the average for every posterior draw (values $\times$ draws), for custom plots; R's |prop_data|, a random share of the rows, is a
% subset of the rows here.

%% Incorporating missing data
% With |'UseMissingData', true|, the trees send missing values left or right ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner
% and Bleich 2015), and |'MissingIndicators', true| adds an indicator of missingness for each column that has missing values. We now use all 201
% cars:

automobileAll = readCsv(fullfile(DATA, 'automobile.csv'));
[X, y] = withoutField(automobileAll, 'log_price');
bart_machine = bartmachine.fit(X, y, 'UseMissingData', true, 'MissingIndicators', true, 'Seed', 1, 'NumChains', 4);
fprintf('Missing data feature ON: n = %d, p = %d\n', numel(y), numel(bart_machine.Features));
summarizeRegression(bart_machine, X, y, 1562);

%%
% (For the least-squares estimate of $\sigma^2$ in the summary, a missing value is replaced by the mean of its column, as the engine does.)
% There are 41 more observations, and $p$ has increased from 41 to 50. The nine new features are two levels of |engine_location| and two of
% |fuel_system| that appear only in rows with missing values, and five indicators of missingness:

[Xc, yc] = withoutField(completeRows(automobileAll), 'log_price');
completeModel = bartmachine.fit(Xc, yc, 'NumSamples', 10, 'NumBurnIn', 10, 'Seed', 1);
completeFeatures = completeModel.Features;
newFeatures = bart_machine.Features(~ismember(bart_machine.Features, completeFeatures));
disp(newFeatures)
check(1592, 'names', newFeatures);

%%
% Missing data are also handled in prediction, and missingness widens the credible intervals. For the rest of this section we use a model
% without the indicators. Suppose that |curb_weight| and |symboling| were unavailable for the 20th car:

bart_machine = bartmachine.fit(X, y, 'UseMissingData', true, 'Seed', 1, 'NumChains', 4);
x_star = rowsOf(X, 20);
before = credibleIntervals(bart_machine, x_star);
x_star.curb_weight = NaN;
x_star.symboling = NaN;
after = credibleIntervals(bart_machine, x_star);
fprintf('%.2f %.2f\n', before, after);
check(1627, 'ci', before); check(1635, 'ci', after);

%%
% To impute missing values instead, do so before calling |fit|.

%% Variable selection
% The procedures of Bleich et al. (2014) compare the inclusion proportions of the features (averaged over 10 models of 20 trees) with their null
% distribution over 100 models of permuted responses, by three rules: Local (each feature against its own null distribution), Global Max
% (against the maximum over all features) and Global SE (against a band of its own null mean and standard deviation with a multiplier shared by
% all). As R, the models of permuted responses get one chain, and the options of the model:

vs = bartmachine.selectVariables(X, y, 'Model', {'UseMissingData', true, 'Seed', 1, 'NumChains', 1});
rules = {'Local', 'GlobalMax', 'GlobalSe'};
ruleLines = [1665 1672 1678];
for r = 1:3
    chosen = vs.(rules{r});
    [~, which] = ismember(chosen, vs.Features);
    [~, order] = sort(-vs.InclusionProportions(which));   % by their share, largest first
    chosen = chosen(order);
    fprintf('%-10s %s\n', rules{r}, strjoin(chosen, ' '));
    check(ruleLines(r), 'names', chosen);
end

%%

bartmachine.plot(vs, 'NumPlot', 30);

%%
% The top panel shows the Local rule: a feature is chosen (a solid dot) if its proportion exceeds its green threshold. The bottom panel shows the
% Global Max threshold (red line) and the Global SE thresholds (blue); features chosen by Global SE only are stars. R's
% |var_selection_by_permute_cv|, which chooses among the three rules by cross-validation, is not in the toolbox.

%% Informed prior information on covariates
% Covariates believed to influence the response can a priori be proposed more often for splitting rules (Bleich et al. 2014). We use the
% Friedman (1991) function,
%
% $$y = 10\sin(\pi x_1 x_2) + 20(x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim N(0, \sigma^2),$$
%
% with $\sigma = 1$, the five predictors that matter and 95 that do not, 500 observations for training and 500 for testing (drawn by R with
% |set.seed(11)|). The weights are normalized internally into probabilities; the five true covariates get ten times the weight of the others:

p = 5; p0 = 95;
prior = [10 * ones(1, p), ones(1, p0)];
[X, y] = withoutField(readCsv(fullfile(DATA, 'friedman_informed_train.csv')), 'y');
[Xtest, ytest] = withoutField(readCsv(fullfile(DATA, 'friedman_informed_test.csv')), 'y');
rmseOf = @(model, X, y) getfield(bartmachine.regressionErrors(y, predict(model, X)), 'rmse');   % by the engine, as R's

bart_machine = bartmachine.fit(X, y, 'Sparse', false, 'Seed', 1, 'NumChains', 4);
bart_machine_informed = bartmachine.fit(X, y, 'CovPriorVec', prior, 'Sparse', false, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n%.6f\n', rmseOf(bart_machine, Xtest, ytest), rmseOf(bart_machine_informed, Xtest, ytest));
check(1811, 'rmse', rmseOf(bart_machine, Xtest, ytest)); check(1820, 'rmse', rmseOf(bart_machine_informed, Xtest, ytest));

%%
% A properly informed prior improves the out-of-sample predictions substantially. (Both fits fix the weights with |'Sparse', false|; see below
% for the default.) Which predictors matter is often unknown. It can be learned: with |'Sparse', true|, the default since version 2.3.0 of the
% engine, the weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the
% burn-in on, and |'CovPriorVec'| gives their prior means:

bart_machine_sparse = bartmachine.fit(X, y, 'Sparse', true, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n', rmseOf(bart_machine_sparse, Xtest, ytest));
check(1838, 'rmse', rmseOf(bart_machine_sparse, Xtest, ytest));

%%
% R also reports the posterior means of the weights (|split_probs| of the fit of the model in R), which single out the five predictors that matter;
% the toolbox does not expose them. Their inclusion proportions tell the same story:

shares = inclusionProportions(bart_machine_sparse);
[shares, order] = sort(shares, 'descend');
for i = 1:7
    fprintf('%-4s %.3f\n', bart_machine_sparse.Features{order(i)}, shares(i));
end

%%
% By default, the indicators of the levels of a factor share the weight of one column. With |'FactorOrders', 30|, every factor with more than
% two levels is represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random sets
% of levels (as in flexBART, Deshpande 2025).

%% Interaction effect detection
% Two variables interact in a tree, in bartMachine's definition, if one is split on below the other along a path from the root to a leaf; the
% counts are summed over the trees and the posterior draws. |bartmachine.interactions| averages them over several models (R's
% |interaction_investigator|). On the Friedman function with 10 covariates (500 observations, drawn by R with |set.seed(12)|), averaged over 25
% models of 20 trees:

[X, y] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
bart_machine = bartmachine.fit(X, y, 'Seed', 1, 'NumChains', 4);
pairs = bartmachine.interactions(X, y, 'NumReplicates', 25, 'Seed', 1, 'NumChains', 4);
bartmachine.plot(pairs, 'NumPlot', 10);

%%
% The interaction of $x_1$ and $x_2$ is the most important one and far ahead of all others: the model captures the single true interaction, the
% term $\sin(\pi x_1 x_2)$. The segments atop the bars are 95% confidence intervals; |pairs.Mean| and |pairs.Sd| have the numbers.

%% Interaction constraints
% The option |'InteractionConstraints'| restricts which predictors may interact: a cell of groups of columns (names, or numbers from 1). Below
% splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are
% unconstrained, and a group of one predictor makes its effect additive. Allowing only the interaction of $x_1$ and $x_2$, and comparing with the
% default model on 1,000 test observations:

[Xtest, ytest] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_test.csv')), 'y');
bart_machine_constrained = bartmachine.fit(X, y, 'InteractionConstraints', {{'X1', 'X2'}, {'X3'}, {'X4'}, {'X5'}}, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n%.6f\n', rmseOf(bart_machine, Xtest, ytest), rmseOf(bart_machine_constrained, Xtest, ytest));
check(1960, 'rmse', rmseOf(bart_machine, Xtest, ytest)); check(1971, 'rmse', rmseOf(bart_machine_constrained, Xtest, ytest));

%%
% The noise predictors $x_6, \ldots, x_{10}$ belong to no group and remain unconstrained. Correct constraints improve the out-of-sample
% performance, as an informed prior does.

%% Split values from a grid
% By default the split value of a rule is drawn from the distinct values of the predictor in the node. With |'NumCuts'|, it is drawn from a grid
% of that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors,
% two with a linear effect (drawn by R with |set.seed(2)|):

[Xh, yh] = withoutField(readCsv(fullfile(DATA, 'heavy_tailed_train.csv')), 'y');
[Xh_test, yh_test] = withoutField(readCsv(fullfile(DATA, 'heavy_tailed_test.csv')), 'y');
bart_machine_default = bartmachine.fit(Xh, yh, 'Seed', 2, 'NumChains', 4);
bart_machine_grid = bartmachine.fit(Xh, yh, 'NumCuts', 100, 'Seed', 2, 'NumChains', 4);
fprintf('%.5f\n%.5f\n', rmseOf(bart_machine_default, Xh_test, yh_test), rmseOf(bart_machine_grid, Xh_test, yh_test));
check(1997, 'rmse', rmseOf(bart_machine_default, Xh_test, yh_test)); check(2013, 'rmse', rmseOf(bart_machine_grid, Xh_test, yh_test));

%%
% The RMSE here is dominated by a few extreme observations; for predictors without heavy tails the grid is neutral or slightly worse, so it is
% not the default.

%% Additions to the sampler
% R's vignette next shows the additions to the sampler of version 2.3.0: a linear part and random intercepts, censored responses, ordinal
% responses, heteroskedastic BART and Bayesian causal forests. The bindings do not wrap them yet, so they are left out here: each is a subsection of
% R's vignette ("A Linear Part and Random Intercepts", "Censored Responses", "Ordinal Responses", "Heteroskedastic BART", "Bayesian Causal
% Forests").

%% Averaging several models
% The Gibbs sampler can spend a long time near one mode of the posterior of the sum of trees, so models built on the same data can differ
% somewhat. Averaging the predictions of several models is a simple way to average over such modes (several chains do this within one model).
% R's |bartMachineArr| builds |R| models (10 by default) with the settings of a given model; |bartmachine.fitArray| builds the same models from
% the data and the options, the first being the model of |bartmachine.fit|, and |bartmachine.averagePrediction| averages their predictions as
% R's |predict_bartMachineArr|. On the Friedman data with 10 covariates and the 1,000 test observations of "Interaction constraints":

[Xarr, yarr] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
[Xarr_test, yarr_test] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_test.csv')), 'y');
bart_machine_arr = bartmachine.fitArray(Xarr, yarr, 10, 'Seed', 1, 'NumChains', 4);   % R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = bartmachine.averagePrediction(bart_machine_arr, Xarr_test);
rmseArr = sqrt(mean((y_hat_arr - yarr_test) .^ 2));
fprintf('%.6f\n', rmseArr);
check(2285, 'rmse', rmseArr);

%%
% The RMSE is lower than that of the single model (above), at ten times the cost.

%% Saving models, and reading them in every language
% A model is saved in the engine's own file format, which every language of bartMachine reads: R with |bart_machine_load| (and writes with
% |bart_machine_save|), and the packages for Python, JavaScript, Ruby, Julia and the others. For the same data, options and seed every language
% writes the same bytes, and a loaded model predicts bit for bit as the saved one did. This is the counterpart of R's "Model persistence" and
% "Backwards compatibility" sections (R's |saveRDS| and its own export format concern R alone). In MATLAB a model can also be stored in a
% MAT-file with the built-in |save|, which keeps the labels of the classes.

bart_machine = bartmachine.fit(X, y, 'Seed', 1, 'NumChains', 4);   % R's bartMachine(X, y, seed = 1), on the Friedman data above
modelFile = [tempname() '.bart'];
save(bart_machine, modelFile);                                     % R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = bartmachine.load(modelFile);                              % R's bart_machine_load, in this or any other language
yHat = predict(loaded, rowsOf(X, 1:4));
fileInfo = dir(modelFile);
sameBits = isequal(yHat, predict(bart_machine, rowsOf(X, 1:4)));
fprintf('%.6f ', yHat); fprintf('\n%.5f %d\n', fileInfo.bytes / 1e6, sameBits);
check(2319, 'y_hat', yHat'); check(2396, 'size', fileInfo.bytes / 1e6); check(2396, 'same', double(sameBits));

%%
% The training data are the Friedman data above ($n = 500$, $p = 10$); the file is that of R, byte for byte, and its size is R's. The file has
% the trees, the $\sigma^2$ draws and how new data are made into the model's features; it has neither the training data nor the labels of the classes of a classification (give them to
% |bartmachine.load|). A loaded model predicts and gives intervals, but functions that need the training data, and the plots of the sampler's
% record, need the model to be fitted again.

%% Reproducibility
% The option |'Seed'| makes a model reproducible. Each chain has its own stream of the xoshiro256++ generator (Blackman and Vigna 2021) started
% from the seed. With |'NumChains'| given, a seeded model is identical for any number of threads: its draws, predictions, intervals and
% probabilities are the same. The seed also determines everything that the functions of many models draw: folds, permutations, replicates.

bm4 = bartmachine.fit(X, y, 'NumChains', 4, 'Seed', 1, 'NumThreads', 4);
bm1 = bartmachine.fit(X, y, 'NumChains', 4, 'Seed', 1, 'NumThreads', 1);
same = isequal(predict(bm4, X), predict(bm1, X));
disp(same)
check(2480, 'same', same);

%%
% Without a seed, models get a random seed and differ from run to run. A model with a given seed is the same on every platform and in every
% language.

%% Features for classification
% The data are the 332 Pima women of |Pima.te| (R package MASS), of whom 109 were diagnosed with diabetes, with seven continuous predictors.
% MASS is under the GPL, so the data are not copied into this repository: |loadPima| downloads them from the Rdatasets collection the first time
% and checks by their SHA-256 that they are the very data that R's vignette uses.

[X, y] = withoutField(loadPima(DATA), 'type');
fprintf('%d No, %d Yes\n', sum(strcmp(y, 'No')), sum(strcmp(y, 'Yes')));

%%
% Building a classification model has the same parameters except $q$ and $\nu$, since there is no $\sigma^2$. In R, the probabilities are those
% of the first level of the response factor, "No", the _target_; in the toolbox, those of the second label in sorted order unless
% |'PositiveClass'| says otherwise, so we give |'PositiveClass', 'No'|. Since version 2.3.0 a classification draws $k$ along with the trees by default
% (|'SampleK'|), so every model finds its own $k$, and R's |bartMachineCV| for classification keeps $k = 2$ as the start and chooses
% $m \in \{50, 200\}$ by the out-of-fold Brier score (the mean squared difference between the predicted probability and the 0/1 outcome); its
% fold models have one chain per core (4). |cvModelClassification| does the same with |crossValidate| and |fit|:

[bart_machine_cv, best, cvStats] = cvModelClassification(X, y, 'No');
fprintf('the winner: k = %g, m = %d\n', best.K, best.NumTrees);
check(2533, 'k', best.K); check(2533, 'num_trees', best.NumTrees);

%%
% |summarizeClassification| shows what R's |print| shows: the split $\hat{R}$, for classification of the number of leaves, and the confusion
% matrix in sample.

summarizeClassification(bart_machine_cv, X, y, 2544);

%%
% The out-of-fold Brier score of each point of the grid ($k$, $m$, Brier score), best first:

fprintf('k = %.1f, m = %3d: %.4f\n', cvStats');
check(2571, 'table', reshape(cvStats', 1, []));

%%
% A numeric response is a regression unless |'Classification', true| is given; cellstr, string,
% categorical and logical responses are classes.
%
% The threshold of the probability of the target above which it is predicted (R's |prob_rule_class|) is the option |'Threshold'| of
% |predictClass|. The model above makes many errors for the true "Yes". Raising the threshold for predicting "No" predicts "Yes" more often; R
% builds a new model with its default settings for it (|bartMachine(X, y, prob_rule_class = 0.7, seed = 1)|), and so do we:

bart_machine_07 = bartmachine.fit(X, y, 'PositiveClass', 'No', 'Seed', 1, 'NumChains', 4);
summarizeClassification(bart_machine_07, X, y, 2609, 0.7);

%%
% This lowers the error for the "Yes" class, at the expense of the "No" class; the threshold can be cross-validated for the objective at
% hand. Out-of-sample statistics by 10-fold cross-validation (R builds the fold models of a classification with one chain per core):

cv = bartmachine.crossValidate(X, y, struct(), 'NumFolds', 10, 'Seed', 1, 'NumChains', 4, 'PositiveClass', 'No');
pNo = cv.Predictions(:, 1);
oos = bartmachine.classificationErrors(strcmp(y, 'No'), pNo);   % the counts, Brier score and log loss, by the engine as R's
confusion = confusionTable(oos.counts, {'No', 'Yes'});
brier = oos.brier_score;
logLoss = oos.log_loss;
fprintf('\nbrier_score %.7f, log_loss %.7f\n', brier, logLoss);
check(2639, 'table', reshape(confusion', 1, [])); check(2649, 'brier_score', brier); check(2649, 'log_loss', logLoss);

%%
% Both probabilities (of the target "No") and labels can be predicted:

prob = predict(bart_machine_cv, rowsOf(X, 1:2));
labels = predictClass(bart_machine_cv, rowsOf(X, 1:2));
fprintf('%.3f %.3f\n', prob);
fprintf('%s %s\n', labels{:});
check(2670, 'prob', prob); check(2676, 'labels', labels);

%%
% In the covariate tests of "Variable effects", the statistic is now the share misclassified, and the $p$ value is the share of the samples, the
% model counted with them, with a _lower or equal_ error. For |age|:

ageTest = bartmachine.permutationTest(X, y, 'Columns', 'age', 'PositiveClass', 'No', 'K', best.K, 'NumTrees', best.NumTrees, 'Seed', 1, ...
    'NumChains', 4);
fprintf('p = %.3f\n', ageTest.PValue);
check(2698, 'pval', ageTest.PValue);
bartmachine.plot(ageTest);

%%
% The effect of |age| is not significant at the 5% level, although it comes close. (R compares the errors after rounding them to three
% decimals, the toolbox without rounding; they agree here.) Partial dependence is now on the probit scale of the probability of the target:

plotPartialDependence(bart_machine_cv, X, 'glu', unique(quantile7(X.glu, levels)));

%%
% As glucose increases, the probit of "No" (not having diabetes) decreases roughly linearly. Credible intervals are on the probability scale of
% the target; prediction intervals do not exist for classification:

ci = credibleIntervals(bart_machine_cv, rowsOf(X, 1:2));
fprintf('%.3f %.3f\n', ci');
check(2746, 'ci', ci');

%%
% |posterior| returns the draws of the probabilities.

%% More than two classes
% A response with three or more classes makes a model of three or more classes (|bartmachine.fit| with such a response, or
% |bartmachine.fitMulticlass|), with R's methods |'sequential'|, |'probit_independent'| (the default) and |'probit'|. R's example draws a training
% sample of the iris data with R's random numbers (|sample(150, 100)| after |set.seed(1)|), which no other language can draw, and the repository
% does not hold that sample, so it is not repeated here; |GettingStarted.m| shows such a model.

%% Models built on the fits
% Version 2.3.0 adds five models that are built from the regression and classification models of the previous sections: causal effects of a
% treatment, survival times, competing risks, recurrent events, and responses with many zeros. Each derives data from the user's, fits one or
% more ordinary BART models to them and summarizes their posterior draws. All of this is done by the C++ engine, so the same models are in every
% language that the engine is bound to: in MATLAB |bartmachine.fitCausal|, |fitSurvival|, |fitCompetingRisks|, |fitRecurrent| and |fitHurdle|,
% which return a |bartmachine.WrapperModel|. They take the options of |bartmachine.fit| that set the prior and the chains (|'NumTrees'|,
% |'NumSamples'|, |'Seed'|, ...), with the same defaults; as above, |'NumChains', 4| stands for R's 4 cores. Their results are structs with a
% field per name of R. Prior weights of the covariates, interaction constraints and missing covariate values work as in |bartmachine.fit| (the
% last subsection). R draws the data of its examples with its random numbers; the repository has them as CSV files.

%% Causal effects of a treatment
% |bartmachine.fitCausal| estimates the effect of a binary treatment $z$ on a response as Hill (2011) proposed. The response surface
% $f(\mathbf{x}, z)$ is a BART model with the treatment as one more covariate. Every unit is predicted under treatment and under control, and the
% differences $f(\mathbf{x}_i, 1) - f(\mathbf{x}_i, 0)$ of the posterior draws are draws of the individual (conditional) effects. Their averages
% over all units, the treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the controls
% (ATC); they are averages over the units in the data. By default a probit BART model of the treatment is fit first, and its posterior mean, the
% estimated propensity score, becomes a covariate of the response model, which protects against the confounding that the regularization of the
% trees can cause (Hahn et al. 2020). A binary response is fit by classification, and the effects are then differences of probabilities. The data
% are R's (|set.seed(1)|, $n = 500$):

causalData = readCsv(fullfile(DATA, 'causal.csv'));
causal = bartmachine.fitCausal(struct('x1', causalData.x1, 'x2', causalData.x2), causalData.z, causalData.y, 'Seed', 1, 'NumChains', 4);
s = summary(causal);
fprintf('n = %d (%d treated), propensity score as covariate: estimated\n', s.num_units, s.num_treated);
fprintf('overlap rule "sd" flags %d units\n', s.num_flagged);
estimates = [s.estimates, s.num_averaged(:)];   % ATE, ATT, ATC: estimate, sd, lower, upper, n
names = {'ATE', 'ATT', 'ATC'};
for i = 1:3, fprintf('%s %8.3f %8.4f %8.3f %8.3f %4d\n', names{i}, estimates(i, :)); end
check(2927, 'estimates', reshape(estimates', 1, [])); check(2927, 'treated', s.num_treated); check(2927, 'flagged', s.num_flagged);

%%
% |fitResults(causal)| holds the posterior mean, standard deviation and credible interval of every unit's effect (|cate_mean|, ...) and their draws
% (|cate_draws|); |predict(causal, X)| gives them at new covariates. Where treated and control units do not overlap, a unit's counterfactual
% prediction is an extrapolation and its posterior is much wider than that of its factual prediction. Units are flagged by the rules of Hill and Su
% (2013) (|'OverlapRule', 'sd'| or |'chisq'|), and are left out of the averages with |'ExcludeFlagged', true|. R's |generics::tidy| gives the
% estimates as a data frame; in MATLAB |estimates(causal)| gives a table (a struct in Octave), here printed with broom's names:

fprintf('%-4s %10s %10s %10s %10s %4s\n', 'term', 'estimate', 'std.error', 'conf.low', 'conf.high', 'n');
for i = 1:3, fprintf('%-4s %10.7g %10.7g %10.7g %10.7g %4d\n', names{i}, estimates(i, :)); end
check(2960, 'tidy', reshape(estimates', 1, []));

%% Survival times
% |bartmachine.fitSurvival| fits survival times in discrete time (Sparapani et al. 2016). The distinct times, or |'NumTimePoints'| quantiles of
% them, form a grid $t_1 < \dots < t_K$. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it
% had the event then and 0 otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard
% $h(t_j \mid \mathbf{x}) = \Phi(f(t_j, \mathbf{x}))$ without assuming proportional hazards, and every posterior draw of $f$ gives one of the
% survival function $S(t_j \mid \mathbf{x}) = \prod_{l \leq j} (1 - h(t_l \mid \mathbf{x}))$. We use the lung cancer data of the R package
% survival, which is under the LGPL: as |Pima.te|, |loadLung| downloads them from the Rdatasets collection the first time and checks that they are
% the very data of R's vignette (its column |ph.ecog| is |ph_ecog| here).

lung = loadLung(DATA);
keep = ~isnan(lung.time) & ~isnan(lung.status) & ~isnan(lung.age) & ~isnan(lung.sex) & ~isnan(lung.ph_ecog);
lungX = struct('age', lung.age(keep), 'sex', lung.sex(keep), 'ph_ecog', lung.ph_ecog(keep));
surv = bartmachine.fitSurvival(lungX, lung.time(keep), double(lung.status(keep) == 2), 'NumTimePoints', 20, 'Seed', 1, 'NumChains', 4);
curves = predict(surv, struct('age', [62; 62], 'sex', [1; 2], 'ph_ecog', [1; 1]), 'Horizon', 365);
fprintf('%7g', curves.times(1:6)); fprintf('\n');
fprintf('%7.3f%7.3f%7.3f%7.3f%7.3f%7.3f\n', curves.survival_mean(1:6, :));
check(3008, 'times', curves.times(1:6)); check(3008, 'survival', reshape(curves.survival_mean(1:6, :), 1, []));

%%

medianSurvival = [curves.median_estimate, curves.median_lower, curves.median_upper];
disp(medianSurvival)
check(3023, 'median', reshape(medianSurvival', 1, []));

%%

rmst = [curves.rmst_mean, curves.rmst_sd, curves.rmst_lower, curves.rmst_upper];
disp(round(10 * rmst) / 10)
check(3031, 'rmst', reshape(rmst', 1, []));

%%
% The rows are the posterior survival curves of a man and a woman of 62, their median survival times in days with 95% credible intervals, and
% their restricted mean survival times over the first year. |hazardRatio| gives the posterior of the ratio of the average hazards of two sets of
% covariates at every grid time and, last, of the hazards summed over the grid (R's row |"average"|). With every patient's sex set to female and
% to male:

women = lungX; women.sex(:) = 2;
men = lungX; men.sex(:) = 1;
hr = hazardRatio(surv, women, men);
average = [hr.mean(end), hr.median(end), hr.lower(end), hr.upper(end)];
disp(average)
check(3050, 'average', average);

%% Competing risks and recurrent events
% |bartmachine.fitCompetingRisks| takes an event code 0 for a censored time and $1, \dots, C$ for the type of event (Sparapani et al. 2020).
% Model $c$ fits the probability of event $c$ at a grid time for subjects at risk that had none of the events $1, \dots, c - 1$ then. The
% likelihood is a product over the models, so their posteriors are independent and their draws can be paired. |predict| adds the cumulative
% incidence of each type of event, |incidence_mean|: a row per grid time, and a column per row of the new data and type of event, type after type.
% In R's simulation (|set.seed(2)|) the rate of event 1 grows with $x_1$ and that of event 2 with $x_2$; we show the 5th, 10th and 15th grid
% times:

risksData = readCsv(fullfile(DATA, 'competing_risks.csv'));
risks = bartmachine.fitCompetingRisks(struct('x1', risksData.x1, 'x2', risksData.x2), risksData.time, risksData.cause, 'NumTimePoints', 15, ...
    'Seed', 1, 'NumChains', 4);
pred = predict(risks, struct('x1', [0.9; 0.1], 'x2', [0.1; 0.9]));
at = [5 10 15];
event1 = pred.incidence_mean(at, 1:2)';   % rows of the new data x grid times
event2 = pred.incidence_mean(at, 3:4)';
fprintf('event_1\n'); disp(round(1000 * event1) / 1000)
fprintf('event_2\n'); disp(round(1000 * event2) / 1000)
check(3072, 'times', pred.times(at)); check(3072, 'event_1', reshape(event1', 1, [])); check(3072, 'event_2', reshape(event2', 1, []));

%%
% |bartmachine.fitRecurrent| fits recurrent events (Sparapani et al. 2020). Each subject has a list of event times and an end of follow-up; its
% records run to the end of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the
% last one, so the intensity can depend on the history. |predict| gives the intensity at every record and its running sum, the expected number of
% events up to that time given the history. R's data (|set.seed(3)|) have a subject per row and the event times in a file of their own:

subjects = readCsv(fullfile(DATA, 'recurrent.csv'));
events = readCsv(fullfile(DATA, 'recurrent_events.csv'));
eventTimes = arrayfun(@(i) events.time(events.subject == i), (1:numel(subjects.x))', 'UniformOutput', false);
recurrent = bartmachine.fitRecurrent(struct('x', subjects.x), eventTimes, subjects.end_time, 'Seed', 1, 'NumChains', 4);
expected = predict(recurrent, struct('x', subjects.x), eventTimes, subjects.end_time);
observed = cellfun(@numel, eventTimes);
recurrentTable = [subjects.x(1:3), subjects.end_time(1:3), observed(1:3), expected.expected_mean(1:3), expected.expected_sd(1:3), ...
    expected.expected_lower(1:3), expected.expected_upper(1:3)];
disp(round(1000 * recurrentTable) / 1000)
check(3109, 'table', reshape(recurrentTable', 1, []));

%% Responses with many zeros
% A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its
% noise is neither normal nor of constant variance. |bartmachine.fitHurdle| fits two models, as in the two-part models of Linero et al. (2020):
% probit BART of whether $y > 0$, with probability $p(\mathbf{x})$, and BART regression of $\log y$ on the rows with $y > 0$, with mean
% $\mu(\mathbf{x})$ and error variance $\sigma^2$. Each pair of posterior draws gives a draw of the mean response
% $p(\mathbf{x}) \exp(\mu(\mathbf{x}) + \sigma^2 / 2)$ and one from the posterior predictive distribution, which is zero with probability
% $1 - p(\mathbf{x})$ and log-normal otherwise. The data are R's (|set.seed(4)|):

hurdleData = readCsv(fullfile(DATA, 'hurdle.csv'));
hurdle = bartmachine.fitHurdle(struct('x1', hurdleData.x1, 'x2', hurdleData.x2), hurdleData.y, 'Seed', 1, 'NumChains', 4);
h = predict(hurdle, struct('x1', [0.1; 0.9], 'x2', [0.5; 0.5]));
hurdleTable = [h.mean, h.lower, h.upper, h.pi_lower, h.pi_upper, h.prob_zero, h.positive_mean];
fprintf('y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean\n');
disp(round(1000 * hurdleTable) / 1000)
check(3143, 'summary', reshape(hurdleTable', 1, []));
fprintf(['y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for ' ...
         'both rows, which have a zero with probability %.3f and %.3f.\n'], h.prob_zero);

%% Prior weights, constraints and missing values
% The options |'CovPriorVec'|, |'InteractionConstraints'|, |'UseMissingData'| and |'MissingIndicators'| of |bartmachine.fit| work in all five
% models and apply to every model each fits: the response and the propensity model of causal effects, the model of every type of event, both parts
% of the hurdle model. The models add columns after the covariates: |treatment| and |propensity_score|, |time|, or |time|, |num_previous| and
% |time_since|. A prior vector with a weight per column of the covariates gives the added columns weight 1; |'AddedWeights'| sets theirs too. An
% added column that no group of |'InteractionConstraints'| names joins every group, so it interacts with every covariate: by default the treatment
% effect can vary with the covariates and the hazard with time. A group may also name an added column (by its name, or by its number after the
% covariates), which then belongs to the groups that name it only. With |'UseMissingData', true| the covariates may have missing values, which the
% trees handle as in |bartmachine.fit| (Kapelner and Bleich 2015) in the propensity model and the person-time records too. Here a quarter of |x2|
% is missing (empty fields of R's data, |set.seed(5)|), and the treatment, in a group of its own, cannot interact with the covariates, so the
% response is additive in it and every unit has the same effect:

optionsData = readCsv(fullfile(DATA, 'wrapper_options.csv'));
causal = bartmachine.fitCausal(struct('x1', optionsData.x1, 'x2', optionsData.x2), optionsData.z, optionsData.y, 'Seed', 1, 'NumChains', 4, ...
    'UseMissingData', true, 'InteractionConstraints', {{'x1', 'x2', 'propensity_score'}, {'treatment'}});
s = summary(causal);
estimates = [s.estimates, s.num_averaged(:)];
disp(estimates)
check(3186, 'estimates', reshape(estimates', 1, []));
f = fitResults(causal);
fprintf('%.7g %.7g\n', min(f.cate_mean), max(f.cate_mean));
check(3204, 'range', [min(f.cate_mean), max(f.cate_mean)]);

%% Interoperability with other languages
% Every language of bartMachine reads and writes the model file of |bart_machine_save|, and a loaded model predicts bit for bit as the saved one.
% R's example saves the model of "Model persistence" and writes its first four rows with |write.csv| (which keeps 15 significant digits) for
% another language to predict; here the file saved above is loaded and predicts those rows, read back from such a CSV file:

friedmanX = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
csvFile = [tempname() '.csv'];
names = fieldnames(friedmanX)';
out = fopen(csvFile, 'w');   % R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE): 15 significant digits
fprintf(out, '%s\n', strjoin(names, ','));
for i = 1:4
    fprintf(out, '%s\n', strjoin(cellfun(@(n) sprintf('%.15g', friedmanX.(n)(i)), names, 'UniformOutput', false), ','));
end
fclose(out);
demo = bartmachine.load(modelFile);   % the file of bart_machine_save, from R or any other language
yNew = predict(demo, readCsv(csvFile));
fprintf('%.6f ', yNew); fprintf('\n');
check(3373, 'y_hat', yNew');
delete(csvFile); delete(modelFile);

%% Discussion
% |bartmachine| gives MATLAB and Octave the engine of the R package: the same models, bit for bit, for the same data, options and seed, and model
% files that every language reads. What R's package does in R itself (the summaries of a model, the searches of |bartMachineCV|, |k_fold_cv|'s
% error statistics, the linearity test) takes a few lines on the out-of-fold predictions and permutation tests that the engine computes, as shown
% above. Not in the toolbox: a Shapiro-Wilk test of its own (its $p$ value is in the title of the QQ plot, to three decimals), R's convergence
% diagnostics beyond $\sigma^2$ (or the number of leaves), the cross-validated choice among the variable selection rules,
% the posterior split probabilities of the sparse prior, the hyperparameter searches other than a grid, and the additions to the
% sampler of version 2.3.0 (a linear part and random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian causal forests),
% which join once the bindings wrap them. R's vignette also compares bartMachine with other
% BART packages in a calibration study (see R's vignette).
%
% The numbers of this vignette are written for |check_vignette.py| when the environment variable |BARTMACHINE_VIGNETTE_NUMBERS| names a file:

target = getenv('BARTMACHINE_VIGNETTE_NUMBERS');
if ~isempty(target)
    fid = fopen(target, 'w'); fprintf(fid, '%s', jsonencode(VIGNETTE_NUMBERS)); fclose(fid);
end

% BEGIN THEORY appendix (made by doc/make_vignette.py from bindings/vignette/theory.md: do not edit)
%% Appendix: Sampling to Modify Tree Structure
% This section provides details on the implementation of Equation (5) (steps 1, 3, ..., $2m-1$), the Metropolis-Hastings step for sampling new
% trees. Recall from Section _Posterior Distribution and Prediction_ that trees can be altered via growing new child nodes from an existing
% terminal node, pruning two terminal nodes such that their parent becomes terminal, or changing the splitting rule in a node.
%
% Below is the Metropolis ratio (Gelman et al. 2004, 291) where the parameter sampled is the tree and the data are the responses unexplained
% by other trees denoted by $\mathbf{R}$. We denote the new, proposal tree with an asterisk and the original tree without the asterisk.
%
% $$\begin{array}{rcl} r = \frac{\mathrm{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} \frac{\mathrm{P}\left(\mathcal{T}_{*}~|~\mathbf{R}, \sigma^2\right)}{\mathrm{P}\left(\mathcal{T}_{}~|~\mathbf{R}, \sigma^2\right)}. \end{array} \qquad (9)$$
%
% We accept a draw from the posterior distribution of trees if a draw from a standard uniform distribution is less than the value of $r$.
% Immediately we note that it is difficult (if not impossible) to calculate the posterior probabilities for the trees themselves. Instead, we
% employ Bayes' rule,
%
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{}~|~\mathbf{R}, \sigma^2\right) = \frac{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{}, \sigma^2\right) \mathrm{P}\left(\mathcal{T}_{}~|~\sigma^2\right)}{\mathrm{P}\left(\mathbf{R}~|~\sigma^2\right)}, \end{array}$$
%
% and plug the result into Equation (9) to obtain:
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
% $$\begin{array}{rcl} \mathrm{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) &=& \mathrm{P}\left(\mbox{GROW}\right) \mathrm{P}\left(\mbox{selecting $\eta$ to grow from}\right) \times \\ \nonumber && \mathrm{P}\left(\mbox{selecting the $j$th attribute to split on}\right) \times \\ \nonumber && \mathrm{P}\left(\mbox{selecting the $i$th value to split on}\right) \\ \nonumber &=& \mathrm{P}\left(\mbox{GROW}\right) \frac{1}{|\mathcal{G}(\mathcal{T}_{})|} \frac{1}{p_{\mbox{adj}}(\eta)} \frac{1}{n_{j\cdot\mbox{adj}}(\eta)}. \end{array} \qquad (10)$$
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
% $\mathcal{N}\left(\mu_\ell,\,\sigma^2\right)$. BART requires $\mu_\ell$ to be integrated out, allowing the Gibbs sampler in Equation (5) to
% avoid dealing with jumping between continuous spaces of varying dimensions (Chipman, George, and McCulloch 2010, 275). Recall that one of
% the BART model assumptions is a prior on the average value of $\mu \sim \mathcal{N}\left(0,\,\sigma^2_\mu\right)$ and thus,
%
% $$\begin{array}{rcl} \mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) = \int_\mathrm{R}\mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\mu_\ell, \sigma^2\right) \mathrm{P}\left(\mu_\ell; \sigma^2_\mu\right) d\mu_\ell, \end{array}$$
%
% which can be shown via completion of the square or convolution to be
%
% $$\begin{array}{rcl} \mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) &=& \frac{1}{\left(2\pi\sigma^2\right)^{n_\ell / 2}} \sqrt{ \frac{\sigma^2}{\sigma^2+ n_\ell \sigma^2_\mu}}  \times \\ && \mbox{exp}\left(-\frac{1}{2\sigma^2} \left(\sum_{i=1}^{n_\ell} \left(R_{\ell_i} - \bar{R}_\ell\right)^2 - \frac{\bar{R}_\ell^2 n_\ell^2}{n_\ell + \frac{\sigma^2}{\sigma^2_\mu}}+ n_\ell \bar{R}_\ell^2\right)\right), \nonumber \end{array} \qquad (11)$$
%
% where $\bar{R}_\ell$ denotes the mean response in the node and $R_{\ell_i}$ denotes the observations $i=1\ldots n_\ell$ in the node.
%
% Since the likelihoods are solely determined by the terminal nodes, the proposal tree differs from the original tree by only the selected
% node to be grown, denoted by $\ell$, which becomes two children after the GROW step denoted by $\ell_L$ and $\ell_R$. Hence, the likelihood
% ratio becomes:
%
% $$\begin{array}{rcl} && \frac{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathrm{P}\left(\mathbf{R}~|~\mathcal{T}_{}, \sigma^2\right)} = \frac{\mathrm{P}\left(R_{\ell_{L,1}}, \ldots, R_{\ell_{L, n_{\ell,L}}}~|~\sigma^2\right) \mathrm{P}\left(R_{\ell_{R,1}}, \ldots, R_{R,\ell_{n_{\ell,R}}}~|~\sigma^2\right)}{\mathrm{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right)}. \end{array} \qquad (12)$$
%
% Plugging Equation (11) into Equation (12) three times yields the ratio for the GROW step:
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
% the opposite direction, we are obligated to grow from node $\eta$. This is similar to Equation (10) with the growable terminal nodes of the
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
% Substituting Equation (11) four times and using some algebra, the following expression is obtained for the ratio:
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
% Pratola, M T, H A Chipman, D Higdon, R E McCulloch, and W Rust. 2013. "Parallel Bayesian Additive Regression Trees." University of Chicago.
%
% [^1]: In the original formulation, Chipman, George, and McCulloch (2010) include an additional alteration called SWAP. Due to the complexity
% of the bookkeeping associated with this alteration, we do not implement it.
% END THEORY appendix
