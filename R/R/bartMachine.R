#' Build a BART Model
#'
#' @description
#' Builds a BART model for regression or classification.
#' @param X Data frame of predictors. Factors are automatically converted to dummies internally.
#' @param y Vector of response variable. If \code{y} is \code{numeric} or \code{integer}, a BART model for regression is built. If \code{y} is a factor with two levels, a BART model for classification is built,
#'   and with more than two levels a multiclass model (see \code{multiclass_method}; an ordered factor with more than two levels gives an ordinal model instead).
#'   If \code{y} is an ordered factor with three or more levels, a cumulative probit model is built (version 2.3.0): \eqn{y = k} when
#'   \eqn{c_{k-1} < f(x) + \epsilon \le c_k}, \eqn{\epsilon \sim N(0, 1)}, with \eqn{c_1 = 0} and the other cutpoints sampled by a Metropolis step
#'   with the latent variables integrated out. \code{predict} then returns a matrix of class probabilities (or, with \code{type = "class"}, the
#'   most probable levels), and \code{\link{get_cutpoints}} the draws of the cutpoints.
#' @param Xy A data frame of predictors and the response. The response column must be named ``y''.
#' @param num_trees The number of trees to be grown in the sum-of-trees model.
#' @param num_burn_in Number of MCMC samples to be discarded as ``burn-in''. Large or sparse problems may need many more
#'   than the default; see the section ``Length of the burn-in'' below.
#' @param num_samples Number of MCMC samples to draw from the posterior distribution of \eqn{\hat{f}(x)}. Default (\code{NULL}, since version 2.3.0): 1500 for binary
#'   classification with a sampled \code{k} (\code{sample_k}, the default there), whose draws are more autocorrelated, so that the effective number of draws of
#'   \eqn{f(x)} is about that of 1000 draws with a fixed \code{k}; 1000 for all other models. A longer burn-in did not have that effect.
#' @param alpha Base hyperparameter in tree prior for whether a node is nonterminal or not.
#' @param beta Power hyperparameter in tree prior for whether a node is nonterminal or not.
#' @param k For regression, \code{k} determines the prior probability that \eqn{E(Y|X)} is contained in the interval \eqn{(y_{min}, y_{max})}, based on a normal distribution. For example, when \eqn{k=2}, the prior probability is 95\%. For classification, \code{k} determines the prior probability that \eqn{E(Y|X)} is between \eqn{(-3,3)}. Note that a larger value of \code{k} results in more shrinkage and a more conservative fit.
#'   The default is 2, and 5 when \code{quantile} is given (see the section ``Quantile regression''). A \code{k} that you give is always used as it is.
#' @param q Quantile of the prior on the error variance at which the data-based estimate is placed. Note that the larger the value of \code{q}, the more aggressive the fit as you are placing more prior weight on values lower than the data-based estimate. Not used for classification.
#' @param nu Degrees of freedom for the inverse \eqn{\chi^2} prior. Not used for classification.
#' @param prob_rule_class Threshold for classification. Any observation with a conditional probability greater than \code{prob_rule_class} is assigned the ``positive'' outcome. Note that the first level of the response is treated as the ``positive'' outcome and the second is treated as the ``negative'' outcome.
#' @param mh_prob_steps Vector of prior probabilities for proposing changes to the tree structures: (GROW, PRUNE, CHANGE)
#' @param debug_log Ignored (with a warning when \code{TRUE}): the Java engine of 1.x wrote a log file with it.
#' @param run_in_sample If TRUE, in-sample statistics such as \eqn{\hat{f}(x)}, Pseudo-\eqn{R^2}, and RMSE are computed. Setting this to FALSE when not needed can decrease computation time.
#' @param s_sq_y How the data-based estimate of the error variance, on which its prior is based, is computed. \code{"mse"} (the default): the mean squared residual of an ordinary least
#'   squares regression on the predictors or, if that leaves fewer than a fifth of its rows as degrees of freedom, the variance of the response. With almost as many predictors (columns of the model matrix) as
#'   rows, the residuals are small whatever the noise is, and prediction intervals would be too narrow. \code{"mse_df"}: the sum of the squared residuals divided by the degrees of freedom of the regression
#'   (the textbook estimate), however few they are. \code{"var"}: the variance of the response, which the other two also use if there are as many predictors as rows or more. Not used in classification.
#' @param sig_sq_est Pass in an estimate of the maximum sig_sq of the model, on the scale of the response (as the \code{sig_sq_est} of a built model is). It is then used instead of the estimate described in \code{s_sq_y} to set the prior on the error variance (before version 1.4.5 it was stored but not used). This is useful to cache somewhere and then pass in during cross-validation since the default method of estimation is a linear model. In large dimensions, linear model estimation is slow. Not used in classification.
#' @param print_tree_illustrations If \code{TRUE}, the trees of every posterior sample are drawn side by side to a PNG file in the working
#'   directory (\code{BART_sample_00001.png}, ...) after the model is built. This is slow; use it with few trees and samples.
#' @param cov_prior_vec Vector assigning relative weights to how often a particular variable should be proposed as a candidate for a split. The vector is internally normalized so that the weights sum to 1. Note that the length of this vector must equal the length of the design matrix after dummification and augmentation of indicators of missingness (if used). To see what the dummified matrix looks like, use \code{\link{dummify_data}}. See Bleich et al. (2014) for more details on when this feature is most appropriate.
#' @param interaction_constraints A list of vectors indicating where the vectors are sets of elements allowed to interact with one another. The elements in each
#'   vector correspond to features in the data frame \code{X} specified by either the column number as a numeric value or the column
#'   name as a string (a factor stands for all its dummies) e.g. \code{list(c(1, 2), c("nox", "rm"))}. The elements of the vectors can be reused among components for any
#'   level of interaction complexity you wish. Default is \code{NULL} which corresponds to the vanilla modeling procedure where
#'   all interactions are legal. For a pure generalized added model, use \code{as.list(seq(1 : p))} where \code{p}
#'   is the number of columns in the design matrix \code{X}. The constraints apply along the whole path from the root of a tree: below
#'   splits on constrained features, a node can be split only on features that share one component with all of them. So with
#'   \code{list(c(1, 2), c(1, 3))}, features 2 and 3 never interact. (In versions before 2.0 only the split right above a node
#'   counted, so they could interact through feature 1.) Features in no component are unconstrained, except that they are not
#'   split on below constrained ones.
#' @param use_missing_data If TRUE, the missing data feature is used to automatically handle missing data without imputation. See Kapelner and Bleich (2015) for details.
#'   It helps most when whether a value is missing carries information about the response. When values go missing because of
#'   their own size (self-masking), mean imputation does nearly as well, since the trees can split off the imputed value; in
#'   the package's benchmarks the two were within about 2\%. Imputations that fill in varying values, such as missForest,
#'   lose that signal, and there the native handling is better (Kapelner and Bleich 2015).
#'   The fit estimates the response given the observed values and which values are missing, so predictions need no assumption about why values are
#'   missing, but they do need new data to go missing in the same way as the training data.
#' @param missing_indicators If TRUE, additional indicator variables for whether or not an observation in a particular column is missing are included. See Kapelner and Bleich (2015) for details.
#' @param impute_for_lm If TRUE, when computing the data-based estimate of \eqn{\sigma^2}, missing entries are imputed with average value or modal category.
#' @param mem_cache_for_speed Speed enhancement that caches the predictors and the split values that are available at each node for selecting new rules. If the number
#'   of predictors is large, the memory requirements become large. We recommend keeping this on (default) and turning it off if you experience out-of-memory errors.
#' @param flush_indices_to_save_RAM No longer needed: the trees never hold the training rows of their nodes, and the functions
#'   \code{node_prediction_training_data_indices} and \code{get_projection_weights} work for every model. It is accepted without a
#'   warning, for scripts written for 1.x.
#' @param serialize No longer needed: every model can be saved with \code{\link{saveRDS}} or \code{save} and loaded again. It is
#'   accepted without a warning, for scripts written for 1.x.
#' @param seed Optional: sets the seed of the engine's random number generator. Default is \code{NULL}, which seeds it randomly.
#'   Every Gibbs chain has its own stream of random numbers derived from \code{seed}, so a model is reproducible (with \code{num_chains} for
#'   any number of cores). So is everything computed from a model with a seed, also what builds more models or draws folds, permutations
#'   and intervals, such as \code{\link{cov_importance_test}}, \code{\link{var_selection_by_permute}}, \code{\link{investigate_var_importance}}
#'   and \code{\link{calc_prediction_intervals}}: calling them again gives the same result. \code{\link{k_fold_cv}} and
#'   \code{\link{bartMachineCV}} take \code{seed} for their folds and models. R's own \code{set.seed()} does not affect models; without a
#'   \code{seed} it determines the random folds.
#' @param use_xoshiro Ignored (with a warning when \code{TRUE}): it chose between the random number generators of the Java engine of
#'   1.x. The C++ engine always uses xoshiro256++.
#' @param verbose Prints information about progress of the algorithm to the screen. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#' @param num_chains Optional: the number of independent MCMC (Gibbs) chains. Default is \code{NULL}, which runs one chain per core
#'   (see \code{\link{set_bart_machine_num_cores}}), as in earlier versions. Otherwise \code{num_chains} chains are run on the
#'   cores, at most one chain per core at a time. Each chain has its own burn-in of \code{num_burn_in} samples and draws
#'   \code{num_samples / num_chains} (rounded up) samples after burn-in. A chain's seed (see \code{seed}),
#'   burn-in and samples depend only on \code{num_chains} and its index, so with a \code{seed} and \code{num_chains} the model
#'   is the same for any number of cores. More chains than cores take longer (every chain repeats the burn-in), fewer chains than
#'   cores leave cores idle during model construction. For large training sets, see the section
#'   ``Number of chains'' below.
#' @param dispersed_starts If \code{TRUE}, each MCMC (Gibbs) chain starts from trees drawn from the tree prior instead of from
#'   stumps, so that the chains start in different places. Each starting tree grows from its root: a node at depth \eqn{d} splits
#'   with probability \eqn{\alpha (1 + d)^{-\beta}} (where \eqn{\alpha} and \eqn{\beta} are \code{alpha} and \code{beta}), provided it has at least two observations and a predictor with
#'   two or more distinct values among them. The split variable is drawn using \code{cov_prior_vec} (and \code{interaction_constraints}),
#'   the split value is drawn uniformly among the node's possible split values and missing data (see \code{use_missing_data}) is sent
#'   left or right at random, just as when the sampler grows a tree. Each leaf value is drawn from its prior
#'   \eqn{N(0, \sigma^2_\mu)}. Each chain draws its starting trees from its own random number generator, so results are still
#'   reproducible with a \code{seed} and, with \code{num_chains}, the same for any number of cores. Default is \code{FALSE}: every
#'   chain starts from stumps with leaves at zero, as in earlier versions.
#'   Trees drawn from the prior are about as large as typical posterior trees, so this changes only the first few dozen
#'   iterations: in the package's study it left accuracy, interval coverage and \eqn{\hat{R}}{R-hat} unchanged after the default
#'   burn-in, except with about 1000 predictors, where it was 3-9\% worse in RMSE.
#' @param thin The thinning of the MCMC (Gibbs) chains, a positive integer. Default is \code{1L} (no thinning), as in earlier
#'   versions. With \code{thin = k}, each chain runs \code{k} Gibbs sweeps after burn-in for every draw it keeps and keeps only
#'   the last of them, so it runs \code{k} times its share of \code{num_samples} sweeps after burn-in.
#'   \code{num_samples} is still the number of draws kept (over all chains) and the burn-in is unaffected. Thinning
#'   costs about \code{k} times the post burn-in sampling time but no extra memory for the kept trees and no extra prediction time, as
#'   the same number of draws is kept. BART chains mix slowly, so successive draws are strongly autocorrelated: thinning lets each
#'   chain travel further for the same number of kept draws, which lowers \eqn{\hat{R}}{R-hat} and raises the effective sample size
#'   per kept draw (see \code{\link{bart_machine_convergence_diagnostics}}). With a \code{seed}, the draws kept with \code{thin = k}
#'   are those of the same sweeps of the chains run without thinning (every \code{k}-th sweep after burn-in). The record of the
#'   \eqn{\sigma^2} draws (\code{get_sigsqs(after_burn_in = FALSE)}, \code{plot_convergence_diagnostics}) and of the
#'   Metropolis-Hastings acceptances keeps every sweep; everything computed from the kept draws (predictions, intervals, variable
#'   counts, \code{get_sigsqs()}, the convergence diagnostics) uses the kept sweeps only.
#' @param num_cuts \code{NULL} (the default) or a positive integer (at most \eqn{10^6}). By default the split value of a new split rule is drawn
#'   uniformly among the distinct values of the split variable in the node (less the largest). With \code{num_cuts}, it is drawn
#'   uniformly among the cuts of a grid of \code{num_cuts} evenly spaced values strictly inside the variable's range in the
#'   training data (\eqn{\min + k (\max - \min) / (c + 1)} for \eqn{k = 1, \ldots, c} with \eqn{c} = \code{num_cuts}) that split
#'   the node's observations, as dbarts (\code{numcut} with \code{usequants = FALSE}) and BayesTree do (dbarts' default is
#'   \code{numcut = 100}). In a node where no cut of the grid falls between the smallest and largest value of the variable, the
#'   node's distinct values are used as by default. The tree prior is uniform over the same split values, so the sampler
#'   targets the posterior under that prior. Relative to the data, a grid that is uniform in value space has few cuts where a
#'   variable's values are dense and many among its extreme values, which it isolates more easily, so it suits heavy-tailed
#'   predictors: in our benchmarks a 100-cut grid gave about 1.4 times lower
#'   RMSE on a small dataset with heavy-tailed predictors (\code{cpu}, 209 rows, one of which makes up most of the error) and 7\% lower on one classification dataset, but was 4--8\%
#'   worse on three others and neutral on five. It is therefore an option, not the default. A binary variable (e.g. a dummy of
#'   a factor) is split the same way by every cut. With \code{use_missing_data = TRUE}, the cuts are found from the node's
#'   non-missing values and the missing values are sent left or right as by default. Default is \code{NULL}: the node's
#'   distinct values, as in earlier versions.
#'
#' @param change_any_node The CHANGE step of the sampler gives a node a new split rule. By default (\code{FALSE}) it picks among the nodes
#'   whose two daughters are leaves. If \code{TRUE}, it picks among all split nodes, as in BayesTree and dbarts, and
#'   the rules below the node are carried over to its new daughters. Both sample the same posterior, but moving a split near the root in one step can help
#'   the sampler when few of very many predictors matter: in the package's benchmarks, with 1,000 predictors the RMSE
#'   was about 4\% lower together with more CHANGE steps (\code{mh_prob_steps = c(0.15, 0.15, 0.7)}), while on eight other datasets it made
#'   no difference. It takes 5--20\% more time.
#'
#' @param sample_k If \code{TRUE}, the prior variance of the leaf values, which \code{k} sets, is a parameter with a prior of its own and is drawn
#'   in every Gibbs iteration, so the data decide how strongly the trees are shrunk. \code{k} is then only the start of the chains. The prior is
#'   inverse gamma with shape 3. For regression its rate is \eqn{\widehat{Var}(y)/(2m)}{Var(y)/(2m)} (with \eqn{y} scaled to a range of 1), as in the
#'   package stochtree, where \eqn{m} is \code{num_trees}. For classification (since version 2.3.0) its mean is the variance of the leaf values that \code{k} sets,
#'   \eqn{9/(k^2 m)}{9 / (k^2 m)} (rate \eqn{18/(k^2 m)}{18 / (k^2 m)}, \eqn{4.5/m} at \code{k = 2}); stochtree's rate \eqn{1/m} shrank the trees too much where few of many predictors
#'   matter (credible intervals of the probabilities covered 0.86 instead of 0.98 with 300 predictors and 250 records). The draws are in \code{fit$ks}, a matrix like \code{fit$sigsqs}; \code{summary} gives their mean, and
#'   \code{\link{bart_machine_convergence_diagnostics}} how well they mix. \code{k} mixes more slowly than the predictions; since version 2.3.0 models for binary classification also move \code{k} together with
#'   all leaf values, with the latent responses integrated out, which gives it several times as many effective draws. Default (\code{NULL}, since version 2.3.0): \code{TRUE} for
#'   binary classification, where in the package's calibration study it lowered the Brier score on real data, and \code{FALSE} (\code{k} is fixed) for regression, where it made no difference,
#'   and for multiclass and ordinal models, for which it was not studied. Before 2.3.0 the default was \code{FALSE}.
#'
#' @param num_warm_start This many of the first burn-in iterations draw every tree from its root down instead of changing it at one node: each node is split, or
#'   not, after scoring the split values of all predictors by their likelihood (the grow-from-root step of He and Hahn 2023; with more than about 100 split values, a part of them). The sampler
#'   starts from good trees then. In the package's benchmarks with 50 trees, 5 of them lowered the RMSE on the dataset pole from 9.5 to 7.5, as 2,000 burn-in iterations did in more time, and
#'   on data with 1,000 predictors from 7.1 to 1.3, which a long burn-in did not (5.3); on most data they made no difference. One takes
#'   as long as tens of ordinary iterations with 10 predictors, and more with more of them. The trees that are kept are still those of the ordinary sampler. At most \code{num_burn_in}; default is 0.
#'
#' @param sparse If \code{TRUE}, the probabilities with which the predictors are chosen for splits are parameters with Linero's (2018) sparse Dirichlet prior and are drawn in every
#'   iteration from the second half of the burn-in on, so predictors that are used are chosen more often and the others hardly ever. With few predictors that matter among many this
#'   improves the fit: in the package's benchmarks the RMSE was 33\% lower with 5 of 200 and 39\% lower with 5 of 500 predictors, and the same where all matter. Their posterior means are in \code{fit$split_probs}
#'   (see also \code{\link{investigate_var_importance}}), the draws of the concentration of the Dirichlet distribution in \code{fit$split_concentrations}, a matrix like \code{fit$sigsqs}. The weights
#'   in \code{cov_prior_vec} are then the prior means of the probabilities. The prior of the concentration is that of the package BART. With hundreds of predictors use a longer burn-in (e.g. 1000). Default is \code{TRUE} since version 2.3.0 (\code{FALSE} before); \code{sparse = FALSE}
#'   gives every predictor its fixed weight, as \code{cov_prior_vec} sets it.
#'
#' @param factor_orders How splits treat a factor (or character column) with more than two levels. By default (0) every level is a dummy variable, so a split separates one level from the others. With a number such as 30, the
#'   factor becomes that many numeric predictors, \code{<factor>_order_1}, ..., each with the levels in a random order, so a split sends two random subsets of the levels to the two sides, similar to the package flexBART. This helps
#'   when levels behave alike and there are many of them: in the package's simulations with 200 levels the RMSE of the fit was about 40\% lower, with 50 levels and 500 records 18\% to 42\%, and with 10 levels it
#'   made little difference. Together these predictors are chosen as often as one numeric predictor. The orders depend only on the names of the factor and of its levels, and levels that are only in new data have a place in them too.
#' @param linear_covariates Names of numeric columns of \code{X} that get a linear part, \eqn{y = X_{lin} \beta + f(x) + \epsilon} (as in stan4bart), with
#'   a conjugate normal prior on \eqn{\beta} (on standardized covariates) and one Gibbs step per iteration. The columns are then not predictors
#'   of the trees, so that \eqn{\beta} is identified (trees that also split on a column would share its trend with \eqn{\beta}); to let the trees
#'   model a nonlinear effect of such a column as well, add a copy of it under another name. Works for regression, classification (on the probit scale) and the other response types. The draws of \eqn{\beta} are
#'   returned by \code{\link{get_linear_part}}; predictions and intervals include the linear part. Default \code{NULL}: none.
#' @param random_intercepts The name of a column of \code{X} (a factor or character column) whose groups get random intercepts
#'   \eqn{b_g \sim N(0, \tau^2)}, with a half-Cauchy prior on \eqn{\tau} whose scale is the square
#'   root of the prior estimate of \eqn{\sigma^2} (\code{sig_sq_est}), or 1 for classification and ordinal responses. The column is then not a predictor of the trees. New data must have
#'   the column; a group that was not in the training data gets the intercept 0, and its prediction intervals the extra variance \eqn{\tau^2}.
#'   Default \code{NULL}: none.
#' @param censored For regression: a logical vector, \code{TRUE} where the response is right-censored, i.e. only known to be at least \code{y}
#'   (an accelerated failure time model when \code{y} is a log time). The sampler then draws the censored responses from their truncated normal
#'   distribution in every iteration. Predictions are of the uncensored response. Default \code{NULL}: none.
#' @param y_upper For regression with interval censoring: the upper ends of the intervals in which the responses lie (\code{y} the lower ends);
#'   equal to \code{y} where the response is observed, \code{Inf} where it is right-censored. Give \code{censored} or \code{y_upper}, not both.
#'   Default \code{NULL}: none.
#' @param heteroskedastic If \code{TRUE}, heteroskedastic BART (Pratola et al. 2020): the noise variance is \eqn{s^2(x)}, the prior estimate of
#'   \eqn{\sigma^2} times the product of the leaf values of a second forest of \code{num_variance_trees} trees with inverse gamma leaves, and
#'   the leaf updates of the mean forest weight each row by \eqn{1 / s^2(x)}. Prediction intervals then use \eqn{s^2(x)} of each row; its
#'   posterior is returned by \code{\link{bart_machine_get_sd_posterior}}. Not for a response with many equal values, such as many zeros: where all responses of a region are equal,
#'   \eqn{s(x)} can shrink to almost 0 there, and new responses that differ then have practically no density. Use \code{\link{bart_machine_hurdle}}, \code{\link{bart_machine_count}} or, for few
#'   ordered levels, an ordered factor \code{y}. Regression only. Default \code{FALSE}.
#' @param num_variance_trees The number of trees of the variance forest with \code{heteroskedastic = TRUE}. Default 50.
#' @param variance_prior_sd For \code{heteroskedastic = TRUE} only: how much the standard deviation \eqn{s(x)} of the noise may vary a priori. It is the prior standard
#'   deviation of \eqn{\log s^2(x)}{log s^2(x)}, whatever the number of variance trees, so that before seeing the data \eqn{s(x)} lies with a probability of about 95\% within a
#'   factor of \code{exp(variance_prior_sd)} of the prior estimate of \eqn{\sigma}, above or below: 4.5 for the default 1.5, 2.1 for 0.75 and 1.35 for 0.3. A smaller value
#'   pulls \eqn{s(x)} towards a constant. That can predict the mean better where a small group of rows has responses far from the rest, which the model may otherwise take for
#'   noise, but the intervals follow a noise that does vary less well. In a study on 78 problems (\code{calibration/variance_prior_sd} in the package's repository) the held-out RMSE at
#'   0.75 was 5\% lower than at 1.5 on average, and the 95\% prediction intervals covered 92.8\% instead of 94\% where the noise was highest. From 0.01 to 10.
#' @param ordinal_link The link of an ordinal model (an ordered factor \code{y} with three or more levels): \code{"probit"} (the default) or
#'   \code{"cloglog"}, the cumulative complementary log-log model \eqn{P(y \le k) = 1 - \exp(-\exp(c_k - f(x)))} (since 2.3.0), sampled with latent
#'   exponential times and gamma leaves on the rates (Alam & Linero 2025). Its class-probability intervals are calibrated when the data
#'   are cloglog, where the probit model's are not in the highest level (see the vignette). It cannot be combined with
#'   \code{linear_covariates}, \code{random_intercepts} or censoring.
#' @param multiclass_method How a factor response with more than two levels (K classes) is modelled; see \code{\link{bartMachine_multiclass}}.
#'   \code{"sequential"}: K - 1 binary probit models of P(class k | not one of the classes before k), in the order \code{class_order}.
#'   \code{"probit_independent"}: multinomial probit with independent latent utilities (\eqn{\Sigma = I}), one forest per class.
#'   \code{"probit"}: multinomial probit with K - 1 correlated utilities relative to \code{reference_class}, and their covariance matrix.
#'   \code{"logit"}: multinomial logistic regression with log-linear BART (Murray 2021), one forest per class.
#'   It often gave better class probabilities than the default on real data, but not in simulations, takes longer, and its credible intervals
#'   are too narrow with many classes: see the section on it in \code{\link{bartMachine_multiclass}}.
#'   Ignored for other responses (an ordered factor gives an ordinal model; use \code{factor(y, ordered = FALSE)} for a multiclass model of it).
#'   Default is \code{"probit_independent"}, which does not depend on the order of the levels.
#' @param class_order For \code{multiclass_method = "sequential"}: the levels of \code{y} in the order in which the binary models
#'   split them off (all of them, or all but the last). \code{NULL} (the default): the order of \code{levels(y)}.
#' @param reference_class For \code{multiclass_method = "probit"}: the level whose utility is fixed at 0. \code{NULL} (the default): the last level.
#' @param keep_leaf_y_avg If \code{TRUE}, the kept trees also hold the average response of the training records in every leaf, as models did
#'   up to version 2.2.0, so that \code{\link{extract_raw_node_data}} gives \code{y_avg} and \code{posterior_mean}. The draws are the same
#'   either way. Default \code{FALSE} (since 2.3.0): models are about half the size. \code{\link{bart_machine_export}} keeps the averages,
#'   \code{\link{bart_machine_save}} does not (the engine's model file, shared with the other languages, never holds them).
#' @param response_transform For regression: \code{"none"} (the default), or \code{"log"} to model \eqn{\log(y) = f(x) + \epsilon} for a
#'   response \eqn{y > 0}. Predictions and intervals are on the scale of \code{y}: \code{\link{predict.bartMachine}} gives the posterior mean of
#'   \eqn{E(y | x) = \exp(f(x) + \sigma^2 / 2)} (with \eqn{s^2(x)} for a heteroskedastic model), \code{\link{calc_credible_intervals}} its
#'   credible intervals and \code{\link{calc_prediction_intervals}} intervals for a new \code{y}; \code{\link{k_fold_cv}} gives errors on the scale of
#'   \code{y}, comparable with those of a model of \code{y}. Everything else is about \eqn{\log(y)}: \code{sig_sq_est}, the components
#'   \code{y}, \code{y_hat_train} and \code{residuals} and the in-sample statistics of the model, \code{\link{get_sigsqs}}, the checks of the
#'   assumptions, tests, variable importance, partial dependence and the errors of \code{\link{bartMachineCV}}. It helps when effects and noise are
#'   multiplicative and hurts when the mean is additive on the scale of \code{y}, so compare it with \code{"none"} out of sample. It cannot
#'   be combined with censoring.
#'   With \code{heteroskedastic = TRUE} as well, predict with \code{summarize_posterior_via = "median"} (see \code{\link{predict.bartMachine}}): a few extreme draws can make the posterior mean far too large.
#' @param quantile For regression: a probability strictly between 0 and 1 to model that quantile of the response given the predictors instead of its mean, e.g.
#'   0.5 for the median (quantile BART; see the section ``Quantile regression'' below). Not to be confused with \code{q}, which sets the prior of the
#'   error variance. Default \code{NULL}: the mean.
#' @param nonparametric_errors If \code{TRUE}, the errors are not assumed normal: their distribution is a Dirichlet-process mixture of normals, estimated with the
#'   trees (DPMBART, George et al. 2019), so they may be skewed, have several modes or heavy tails, but their distribution is the same at every \eqn{x}.
#'   Every record's error has the mean and variance of its cluster, \eqn{y_i = f(x_i) + \mu_i + \sigma_i z_i}; see the section Nonparametric errors.
#'   \code{\link{get_error_density}} gives the estimated density and the number of clusters. Regression only; it can be combined with
#'   \code{linear_covariates}, not with \code{heteroskedastic}, \code{random_intercepts}, censoring, \code{response_transform} or \code{num_warm_start}.
#'   Default \code{FALSE}: normal errors.
#' @param error_prior With \code{nonparametric_errors = TRUE}: a list with any of the parts \code{nu}, \code{q}, \code{mean_scale}, \code{max_clusters},
#'   \code{power} and \code{concentration} of the prior, which the section Nonparametric errors explains. \code{NULL} (the default), and parts that are not
#'   given, take the values of George et al. (2019): \code{nu = 10}, \code{q = 0.95}, \code{mean_scale = 10}, \code{max_clusters} a tenth of the number of
#'   records (rounded down, at least 2), \code{power = 0.5}, and no \code{concentration}: it is then sampled. The model's own \code{nu} and \code{q} are not used.
#' @param soft_splits Experimental, a prototype for regression only. If \code{TRUE}, a split sends every record partly to the left and partly to the
#'   right (Linero and Yang 2018): the share that goes left falls smoothly, as a logistic function, from 1 to 0 around the split value, over a distance (the
#'   bandwidth) that every tree learns. The fitted function is then smooth. Only \code{\link{predict.bartMachine}},
#'   \code{\link{bart_machine_get_posterior}}, \code{\link{calc_credible_intervals}}, \code{\link{calc_prediction_intervals}},
#'   \code{\link{bart_predict_for_test_data}}, \code{\link{get_sigsqs}}, \code{print} and \code{summary} work with such a model; other functions, and settings
#'   that soft splits do not support, stop with an error. Default is \code{FALSE}.
#' @param wait If \code{TRUE}, the default, the function returns the model once it is built. If \code{FALSE}, it returns at once and the model is built in the background:
#'   see \code{\link{bart_machine_progress}} for how to follow it, stop it early and get the model.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#' @param num_iterations_after_burn_in The name of \code{num_samples} before version 2.1.0. It works with a warning and becomes an error in 4.0.0.
#'
#' @return
#' Returns an object of class ``bartMachine''. The ``bartMachine'' object contains a list of the following components:
#' 
#'   \item{fit}{The fitted model: the trees of the kept posterior samples as flat arrays (\code{forest}, see
#'     \code{\link{bart_machine_export}} for their layout), the \eqn{\sigma^2} draws and the records of the sampler. Use the
#'     package's functions rather than these fields, whose layout can change.}
#'   \item{train_data_features}{The names of the variables used in the training data.}
#'   \item{training_data_features_with_missing_features.}{The names of the variables used in the training data. If \code{missing_indicators = TRUE}, this also includes dummies for any predictors that contain at least one missing entry (named ``M_<feature>'').}
#'   \item{y}{The values of the response for the training data (their logarithms with \code{response_transform = "log"}).}
#'   \item{y_levels}{The levels of the response (for classification only).}
#'   \item{pred_type}{The type of model: \code{"regression"}, \code{"classification"} (a factor with two levels), \code{"ordinal"} (an
#'     ordered factor with three or more levels) or \code{"multiclass"} (an unordered factor with more than two levels, see
#'     \code{\link{bartMachine_multiclass}}).}
#'   \item{model_matrix_training_data}{The training data with factors converted to dummies.}
#'   \item{num_cores}{The number of cores used to build the BART model.}
#'   \item{num_chains}{The number of MCMC chains run to build the BART model.}
#'   \item{dispersed_starts}{Whether the MCMC chains started from trees drawn from the tree prior.}
#'   \item{thin}{The thinning of the MCMC chains (models built before this setting existed have none and were not thinned).}
#'   \item{num_cuts}{The number of cuts of the split point grid, or \code{NULL} if the split values are the nodes' distinct values.}
#'   \item{sig_sq_est}{The data-based estimate of \eqn{\sigma^2} used to create the prior on the error variance for the BART model.}
#'   \item{time_to_build}{Total time to build the BART model.}
#'   \item{y_hat_train}{The posterior means of \eqn{\hat{f}(x)} for each observation. Only returned if \code{run_in_sample = TRUE}.}
#'   \item{residuals}{The model residuals given by \code{y} - \code{y_hat_train}. Only returned if \code{run_in_sample = TRUE}.}
#'   \item{L1_err_train}{L1 error on the training set. Only returned if \code{run_in_sample = TRUE}.}
#'   \item{L2_err_train}{L2 error on the training set. Only returned if \code{run_in_sample = TRUE}.}
#'   \item{PseudoRsq}{Calculated as 1 - SSE / SST where SSE is the sum of square errors in the training data and SST is the sample variance of the response times \eqn{n-1}. Only returned if \code{run_in_sample = TRUE}.}
#'   \item{rmse_train}{Root mean square error on the training set. Only returned if \code{run_in_sample = TRUE}.}
#' 
#' Additionally, the parameters passed to the function \code{bartMachine} are also components of the list.
#'
#' Besides \code{forest}, \code{fit} holds the \eqn{\sigma^2} draws of every iteration (\code{sigsqs}) and of the kept samples
#' (\code{kept_sigsqs}), the number of leaves (\code{num_leaves}), the draws of the split probabilities and of their concentration with
#' \code{sparse = TRUE} (\code{split_probs}, \code{split_concentrations}), the draws of \code{k} when it is sampled (\code{ks}, see
#' \code{sample_k}), and, for models with \code{linear_covariates}, \code{random_intercepts}, \code{censored}, \code{y_upper},
#' \code{heteroskedastic}, \code{nonparametric_errors} or an ordinal response, \code{augmented}: the draws of the linear part, of the random intercepts and their
#' variance and of the cutpoints (read them with \code{\link{get_linear_part}} and \code{\link{get_cutpoints}}). With
#' \code{heteroskedastic = TRUE}, \code{second_forest} holds the trees of the variance forest (read their posterior with
#' \code{\link{bart_machine_get_sd_posterior}}). The component \code{additions} records these settings. A multiclass model has instead
#' \code{fit$forests}, \code{fit$forest_class} and, for \code{multiclass_method = "probit"}, \code{fit$covariances}, and the components
#' \code{multiclass_method}, \code{probit_num_mc}, \code{p_hat_train}, \code{confusion_matrix} and \code{misclassification_error}.
#'
#' @references
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#' 
#' HA Chipman, EI George, and RE McCulloch. BART: Bayesian Additive Regression Trees.
#' The Annals of Applied Statistics, 4(1): 266--298, 2010. \doi{10.1214/09-AOAS285}
#' 
#' A Kapelner and J Bleich. Prediction with Missing Data via Bayesian Additive Regression
#' Trees. Canadian Journal of Statistics, 43(2): 224--239, 2015. \doi{10.1002/cjs.11248}
#' 
#' J Bleich, A Kapelner, EI George, and ST Jensen. Variable Selection for BART: An Application to
#' Gene Regulation. The Annals of Applied Statistics, 8(3): 1750--1781, 2014. \doi{10.1214/14-AOAS755}
#'
#' H Kozumi and G Kobayashi. Gibbs Sampling Methods for Bayesian Quantile Regression. Journal of Statistical Computation and Simulation, 81(11):
#' 1565--1578, 2011. \doi{10.1080/00949655.2010.496117}
#'
#' BP Kindo, H Wang, T Hanson, and EA Pena. Bayesian Quantile Additive Regression Trees. arXiv:1607.02676, 2016.
#'
#' Y Yang, HJ Wang, and X He. Posterior Inference in Bayesian Quantile Regression with Asymmetric Laplace Likelihood. International Statistical
#' Review, 84(3): 327--344, 2016. \doi{10.1111/insr.12114}
#'
#' R Koenker and JAF Machado. Goodness of Fit and Related Inference Processes for Quantile Regression. Journal of the American Statistical Association,
#' 94(448): 1296--1310, 1999. \doi{10.1080/01621459.1999.10473882}
#'
#' J He and PR Hahn. Stochastic Tree Ensembles for Regularized Nonlinear Regression. Journal of the American Statistical
#' Association, 118(541): 551--570, 2023. \doi{10.1080/01621459.2021.1942012}
#'
#' AR Linero. Bayesian Regression Trees for High-Dimensional Prediction and Variable Selection. Journal of the American Statistical
#' Association, 113(522): 626--636, 2018. \doi{10.1080/01621459.2016.1264957}
#'
#' AR Linero and Y Yang. Bayesian Regression Tree Ensembles that Adapt to Smoothness and Sparsity. Journal of the Royal Statistical
#' Society: Series B, 80(5): 1087--1110, 2018. \doi{10.1111/rssb.12293}
#'
#' YS Tan, O Ronen, T Saarinen, and B Yu. On the Computational Efficiency of Bayesian Additive Regression
#' Trees: An Asymptotic Analysis. arXiv:2406.19958, 2024. \doi{10.48550/arXiv.2406.19958} (version 1 was titled
#' ``The Computational Curse of Big Data for Bayesian Additive Regression Trees: A Hitting Time Analysis'').
#'
#' MT Pratola, HA Chipman, EI George, and RE McCulloch. Heteroscedastic BART via Multiplicative Regression Trees. Journal of
#' Computational and Graphical Statistics, 29(2): 405--417, 2020. \doi{10.1080/10618600.2019.1677243}
#'
#' E George, P Laud, B Logan, R McCulloch, and R Sparapani. Fully Nonparametric Bayesian Additive Regression Trees. Topics in Identification, Limited Dependent
#' Variables, Partial Observability, Experimentation, and Flexible Modeling: Part B (Advances in Econometrics, 40B), 89--110, 2019.
#' \doi{10.1108/S0731-90532019000040B006}
#'
#' V Dorie, G Perrett, JL Hill, and B Goodrich. Stan and BART for Causal Inference: Estimating Heterogeneous Treatment Effects Using the
#' Power of Stan and the Flexibility of Machine Learning. Entropy, 24(12): 1782, 2022. \doi{10.3390/e24121782}
#'
#' @section Nonparametric errors:
#' With \code{nonparametric_errors = TRUE} the pairs \eqn{(\mu_i, \sigma_i^2)} come from a distribution \eqn{G} with a Dirichlet-process prior of concentration
#' \eqn{\alpha} around the base measure \eqn{\sigma^2 \sim \nu\lambda / \chi^2_\nu}, \eqn{\mu | \sigma^2 \sim N(0, \sigma^2 / \kappa)}. The arguments \code{nu} and
#' \code{q} are not used; \code{error_prior} has instead
#' \itemize{
#'   \item \code{nu} (10) and \code{q} (0.95), which set \eqn{\lambda} as \code{nu} and \code{q} do for normal errors: \eqn{\sigma^2} is below its data-based estimate
#'     (\code{sig_sq_est}) with probability \code{q}. The prior is tighter than that of normal errors (3 and 0.9), as several clusters can make up a wide distribution;
#'     its median of \eqn{\sigma^2} is 0.42 times the estimate, instead of 0.25. \code{nu} must be above 2.
#'   \item \code{mean_scale} (10), which sets \eqn{\kappa}: \eqn{\sqrt{\lambda / \kappa}}, the scale of the t distribution of \eqn{\mu}, is the largest absolute residual of
#'     the linear regression on the predictors (of the mean if \code{s_sq_y} leads to the variance of the response) divided by \code{mean_scale}.
#'   \item \code{max_clusters} (a tenth of the number of records, rounded down, at least 2) and \code{power} (0.5): the prior of \eqn{\alpha} is proportional to
#'     \eqn{(1 - (\alpha - \alpha_{min}) / (\alpha_{max} - \alpha_{min}))^{power}} on a grid of 100 values from \eqn{\alpha_{min}} to \eqn{\alpha_{max}}, with which about 1 and
#'     about \code{max_clusters} clusters are the most likely number.
#'   \item \code{concentration} (not set: \eqn{\alpha} is sampled with that prior): a fixed \eqn{\alpha} instead.
#' }
#' The defaults are those of George et al. (2019). When to change them: the base measure ties the spread of every cluster to that of all errors together, so it widens narrow
#' clusters. In the package's simulations \code{error_prior = list(nu = 3, q = 0.9)}, the prior of \eqn{\sigma^2} with normal errors, did better for errors with two narrow
#' modes (a 95\% interval score of 3.62 against 3.93 and an RMSE of \eqn{f} of 0.25 against 0.28 at \eqn{n = 1000}), but had a higher RMSE for heavy-tailed errors at
#' \eqn{n = 250} (0.63 against 0.58); elsewhere the two were close.
#'
#' Only the sum of \eqn{f(x)} and the mean of the errors is identified. What \code{predict}, the posterior draws, the credible intervals and the residuals of the model
#' use is \eqn{E(y | x)}, in every draw \eqn{f(x)} plus the mean of the errors of that draw, and the errors have the mean 0. Prediction intervals are quantiles
#' of the mixture itself, without simulation, including the chance that a new record starts a cluster of its own. \code{\link{get_sigsqs}}, \code{summary} and the convergence
#' diagnostics show the variance of the errors where they show \eqn{\sigma^2} for normal errors. The added time per iteration is proportional to the number of records times
#' the number of clusters.
#'
#' @section Number of chains:
#' The BART sampler can take many iterations to reach the region of high posterior probability, and Tan et al. (2024)
#' show, for a slightly modified version of the sampler, that the number of iterations it needs grows with the
#' number of training observations \eqn{n}. So a fixed number of draws from one chain can approximate the posterior
#' less well as \eqn{n} grows. In their simulations (\eqn{n} from 1,000 to 100,000), splitting a fixed budget of
#' 1,000 posterior draws among 2, 5 or 10 chains, each with the same burn-in, gave a lower RMSE and better coverage of
#' the credible intervals than one chain, and the gain grew with \eqn{n}. They also found that more trees
#' (\code{num_trees}) helped. They did not determine the best number of chains.
#'
#' In practice, when \eqn{n} is large, prefer several chains with fewer draws each to one long chain: set
#' \code{num_chains} and keep \code{num_samples}, which is the total number of draws over all chains.
#' By default there is one chain per core, so a machine with one or two cores runs only one or two chains; setting
#' \code{num_chains} also makes the model the same for any number of cores when a \code{seed} is set. The cost is
#' burn-in: every chain repeats the \code{num_burn_in} burn-in iterations, and chains beyond the number of cores
#' (see \code{\link{set_bart_machine_num_cores}}) run after the first ones finish, so more chains than cores take
#' longer to build.
#'
#' \bold{Recommendation:} for regression, give \code{num_chains = 4} or more instead of running a single chain, which is the default on one core. In the package's own study
#' (\code{calibration/num_chains} in the repository), with the default burn-in and the same 1,000 draws in all, 4 chains had 5\% less error of prediction than one chain on 35 real data sets, and 8 chains 7\%.
#' The 95\% prediction intervals covered 0.954 and 0.958 instead of 0.928, and the predictions varied about a third and a half less from seed to seed. On one core this took
#' 1.3 to 1.6 and 1.9 to 2.3 times as long.
#'
#' More chains are not always better. For classification they gained nothing on 42 real data sets. Where there is almost no noise, 250 iterations of burn-in can be far too few, and then one long chain is better than
#' several short ones (on one data set 8 chains had a 36\% higher error than one chain, and one longer chain a 29\% lower one). And many short chains make the credible intervals for \eqn{f(x)} too wide.
#'
#' To compare the chains, see
#' \code{\link{plot_convergence_diagnostics}} and \code{\link{bart_machine_convergence_diagnostics}}. The defaults are
#' unchanged.
#'
#' @section Length of the burn-in:
#' The default of 250 burn-in iterations is enough for many datasets but not for all. In the package's calibration
#' study, 2,000 burn-in iterations per chain instead of 250 gave a 30\% lower RMSE on a dataset with \eqn{n = 4500}
#' (r_pole) and a 36\% lower RMSE on one with 1,000 predictors of which 3 matter (r_treemodel_high_p), made no
#' difference on the larger real datasets, and gave a 7--10\% higher RMSE on smooth simulated functions with
#' \eqn{n = 1000}. The other BART packages behave the same at 250 iterations on these datasets.
#'
#' The convergence diagnostics cannot tell these cases apart: \code{\link{bart_machine_convergence_diagnostics}}
#' flagged every one of these fits as not converged (largest R-hat of \eqn{f} between 1.4 and 2.8), at 250 and at
#' 2,000 burn-in iterations alike, even where the longer burn-in improved the RMSE by 30\%. So do not choose
#' \code{num_burn_in} by R-hat alone. When \eqn{n} is large (thousands) or there are many predictors of which few may
#' matter, compare a few values of \code{num_burn_in} (e.g. 250, 1000 and 2000) on held-out data, for example with
#' \code{\link{k_fold_cv}}, and keep the one that predicts best. Several chains (see the previous section) also help.
#' Why the package does not find the end of the burn-in by itself is told in \code{vignette("burn-in", package = "bartMachine")}.
#'
#' Since version 2.2.0, \code{num_warm_start} is often the better remedy: with 5 to 15 iterations that draw every tree from the root down, the RMSE on these two datasets was as low as after the longer
#' burn-in or much lower. For most data it changes little: as a default, 5 to 60 such iterations had no clear gain on real data, and 5 raised the RMSE by 8\% on Friedman's
#' function with \eqn{n = 200}.
#'
#' In classification with many records and a rare class (1\% or fewer), the level of the predicted probabilities moves slowly: use more burn-in iterations and samples, and look
#' at \code{\link{bart_machine_convergence_diagnostics}}.
#'
#' @section Quantile regression:
#' With \code{quantile = p} the model is \eqn{y = f(x) + \epsilon} with asymmetric Laplace errors, whose \eqn{p} quantile is 0, so that \eqn{f(x)} is the \eqn{p}
#' quantile of \eqn{y} given \eqn{x}: maximizing this likelihood minimizes the check loss of Koenker and Bassett (Kindo et al. 2016). The errors are a scale
#' mixture of normals (Kozumi and Kobayashi 2011), so every iteration draws a weight and an offset for each record and the trees are updated as usual.
#' \code{\link{predict.bartMachine}} returns the posterior mean of the quantile and \code{\link{calc_credible_intervals}} intervals for it. For an interval that
#' contains a new \code{y} with probability 0.9, fit two models, \code{quantile = 0.05} and \code{quantile = 0.95}, and take the predictions of both.
#'
#' The prior: the sum of the trees has the prior mean \code{quantile(y, p)}, the sample quantile, instead of the middle of the range of \code{y}, and otherwise the
#' prior that \code{k} sets, which is \bold{5 by default for quantile models} instead of 2: the asymmetric Laplace likelihood is more certain than the data are where
#' there are few responses, as near an extreme quantile, so with \code{k = 2} the trees fit noise. In the simulation below \code{k = 5} lowered the error of every
#' quantile, that of the 0.95 quantile from 1.03 to 0.77 with 500 records. Give \code{k} to use another value, and compare values by the \code{check_loss} of
#' \code{\link{k_fold_cv}}. The scale \eqn{s} of the errors, \eqn{E[check loss] = s}, is inverse gamma with the shape \eqn{\nu / 2}{nu / 2}; \code{q} is the prior
#' probability that \eqn{s} is below its estimate \eqn{\hat{\sigma} \phi(\Phi^{-1}(p))}, the expected check loss of normal errors with the variance
#' \code{sig_sq_est}. So \code{nu}, \code{q}, \code{s_sq_y} and \code{sig_sq_est} mean what they do for \eqn{\sigma^2}{sigma^2} otherwise. What the model
#' reports as \eqn{\sigma^2}{sigma^2} (\code{\link{get_sigsqs}}, the checks of convergence) is the variance of these errors,
#' \eqn{s^2 (1 - 2p + 2p^2) / (p (1 - p))^2}: a number of the working model, not the noise of \code{y}.
#'
#' Two cautions. The asymmetric Laplace likelihood is a device to get the quantile, not a model of the noise, so the \bold{credible intervals are not
#' automatically calibrated}: they can cover too little or too much, more so for extreme quantiles (Yang, Wang and He 2016). In the
#' package's simulation with right-skewed noise (\code{calibration/quantile_bart} in the repository) 95\% intervals covered 0.93 to 0.97 for the quantiles 0.05 to 0.75 but
#' only 0.72 to 0.76 for 0.95, the side with few responses (with \code{k = 5}, the default). And models of different quantiles are
#' fitted separately, so \bold{their predictions can cross}; where the lower one is above the other, sort them.
#'
#' Instead of the squared-error statistics the model has \code{check_loss_train}, the mean check loss in the training data; \code{PseudoR1}, 1 minus its ratio to
#' that of the sample quantile (Koenker and Machado 1999); and \code{share_below_train}, the share of the responses at most their fitted values, about \code{p}
#' for a good fit. \code{\link{k_fold_cv}} and \code{\link{bart_predict_for_test_data}} return the same out of sample. It can be combined with
#' \code{linear_covariates}, \code{random_intercepts} (whose predictions are the quantile given the group; 0 stands for the intercept of a new one), missing data
#' and the options of the trees, but not with \code{censored}, \code{y_upper}, \code{heteroskedastic}, \code{response_transform}, \code{num_warm_start} or a
#' response that is not numeric. \code{\link{calc_prediction_intervals}}, \code{\link{bartMachineCV}}, the checks of the assumptions and the functions that
#' refit the model stop with an error.
#'
#' @section Quiet mode:
#' \code{options(bartMachine.verbose = FALSE)} silences the package's messages for the session: the start-up message (when set
#' before \code{library(bartMachine)}), the messages of building a model (\code{bartMachine}, \code{build_bart_machine},
#' \code{bartMachineCV}, \code{bart_machine_bcf}), of predicting (\code{predict}, \code{bart_predict_for_test_data},
#' \code{bart_machine_get_posterior}), of \code{set_bart_machine_num_cores}, \code{cov_importance_test}, \code{linearity_test},
#' \code{var_selection_by_permute} and \code{var_selection_by_permute_cv}. It is the default of their \code{verbose} argument, which
#' still wins when given. Output that is asked for is unchanged: \code{print}, \code{summary}, the convergence diagnostics and the
#' plots. Results do not depend on it.
#'
#' @section Changes from bartMachine 1.x:
#' In bartMachine >= 2.0 the engine is written in C++, and neither Java nor rJava is needed.
#' \itemize{
#'   \item \code{options(java.parameters = ...)} has no effect: memory is managed by R and the operating system.
#'   \item Every model can be saved with \code{\link{saveRDS}}; \code{serialize} and \code{flush_indices_to_save_RAM} are no longer needed.
#'   \item Models saved by 1.x hold Java objects, which this version cannot read. Export them with
#'     \code{bart_machine_export} of version 1.4.5 and read the files with \code{\link{bart_machine_import}}.
#'   \item The same \code{seed} gives other random numbers than in 1.x, so results differ by Monte Carlo error.
#'   \item \code{replace_missing_data_with_x_j_bar}, \code{impute_missingness_with_rf_impute} and \code{num_rand_samps_in_library} were
#'     removed: use \code{use_missing_data = TRUE}, or impute the data before.
#'   \item \code{use_xoshiro}, \code{debug_log} and the option \code{bartMachine.use_gpu} are ignored, with a warning once per session.
#' }
#'
#' @seealso
#' \code{\link{bartMachineCV}}, \code{\link{plot_convergence_diagnostics}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function is parallelized by the number of cores set by \code{\link{set_bart_machine_num_cores}}. By default each core will create an
#' independent MCMC chain of size \cr
#' \code{num_burn_in} \eqn{+} \code{num_samples / bart_machine_num_cores}. If \code{num_chains} is set,
#' \code{num_chains} chains of size \code{num_burn_in} \eqn{+} \code{num_samples / num_chains} are run on the cores instead.
#'
#' @examples
#' \dontrun{
#' ##regression example
#' 
#' ##generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' summary(bart_machine)
#' 
#' ##Build another BART regression model
#' bart_machine = bartMachine(X,y, num_trees = 200, num_burn_in = 500,
#' num_samples = 1000)
#' 
#' ##Classification example
#' 
#' #get data and only use 2 factors
#' data(iris)
#' iris2 = iris[51:150,]
#' iris2$Species = factor(iris2$Species)
#' 
#' #build BART classification model
#' bart_machine = build_bart_machine(iris2[ ,1:4], iris2$Species)
#' 
#' ##get estimated probabilities
#' phat = bart_machine$p_hat_train
#' ##look at in-sample confusion matrix
#' bart_machine$confusion_matrix
#' }
#'
#' @aliases build_bart_machine
#' @export
bartMachine = function(
	X = NULL, 
	y = NULL, 
	Xy = NULL, 
    num_trees = 50, #found many times to not get better after this value... so let it be the default, it's faster too 
    num_burn_in = 250, 
    num_samples = NULL, 
    alpha = 0.95,
    beta = 2,
    k = if (is.null(quantile)) 2 else 5, #as in build_bart_machine()
    q = 0.9,
    nu = 3.0,
    prob_rule_class = 0.5,
    mh_prob_steps = c(2.5, 2.5, 4) / 9, #only the first two matter
    debug_log = FALSE,
    run_in_sample = TRUE,
    s_sq_y = "mse", # "mse", "mse_df" or "var"
	sig_sq_est = NULL,
    print_tree_illustrations = FALSE, #POWER USERS ONLY
    cov_prior_vec = NULL,
	interaction_constraints = NULL,
    use_missing_data = FALSE,
    missing_indicators = FALSE,
    impute_for_lm = TRUE,
    mem_cache_for_speed = TRUE,
	flush_indices_to_save_RAM = TRUE,
	serialize = FALSE,
	seed = NULL,
	use_xoshiro = FALSE,
    verbose = getOption("bartMachine.verbose", TRUE),
	num_chains = NULL,
	dispersed_starts = FALSE,
	thin = 1L,
	num_cuts = NULL,
	change_any_node = FALSE,
	sample_k = NULL,
	num_warm_start = 0L,
	sparse = TRUE,
	factor_orders = 0L,
	linear_covariates = NULL,
	random_intercepts = NULL,
	censored = NULL,
	y_upper = NULL,
	heteroskedastic = FALSE,
	num_variance_trees = 50L,
	variance_prior_sd = 1.5,
	ordinal_link = "probit",
	multiclass_method = "probit_independent",
	class_order = NULL,
	reference_class = NULL,
	keep_leaf_y_avg = FALSE,
	response_transform = "none",
	quantile = NULL,
	nonparametric_errors = FALSE,
	error_prior = NULL,
	soft_splits = FALSE,
	wait = TRUE,
		...,
		num_iterations_after_burn_in){ #the old name of num_samples: bartXViz looks for it in the list of arguments
  accept_old_names(c(list(...), if (!missing(num_iterations_after_burn_in)) list(num_iterations_after_burn_in = num_iterations_after_burn_in)))
  # Validate arguments
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_data_frame(Xy, null.ok = TRUE)
  assert_int(num_trees, lower = 1)
  assert_int(num_burn_in, lower = 0)
  assert_int(num_samples, lower = 1, null.ok = TRUE)
  assert_number(alpha, lower = 0, upper = 1)
  assert_number(beta, lower = 0)
  assert_number(k, lower = .Machine$double.eps)
  assert_number(q, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
  assert_number(nu, lower = .Machine$double.eps)
  assert_number(prob_rule_class, lower = 0, upper = 1)
  assert_numeric(mh_prob_steps, len = 3, lower = .Machine$double.eps)
  assert_flag(debug_log)
  assert_flag(run_in_sample)
  assert_choice(s_sq_y, c("mse", "mse_df", "var"))
  assert_number(sig_sq_est, lower = .Machine$double.eps, finite = TRUE, null.ok = TRUE)
  assert_flag(print_tree_illustrations)
  assert_numeric(cov_prior_vec, lower = .Machine$double.eps, finite = TRUE, any.missing = FALSE, min.len = 1, null.ok = TRUE)
  assert_list(interaction_constraints, null.ok = TRUE)
  assert_flag(use_missing_data)
  assert_flag(missing_indicators)
  assert_flag(impute_for_lm)
  assert_flag(mem_cache_for_speed)
  assert_flag(flush_indices_to_save_RAM)
  assert_flag(serialize)
  assert_int(seed, null.ok = TRUE)
  assert_flag(use_xoshiro)
  assert_flag(verbose)
  assert_int(num_chains, lower = 1, null.ok = TRUE)
  assert_flag(dispersed_starts)
  assert_count(thin, positive = TRUE)
  assert_int(num_cuts, lower = 1, upper = 1e6, null.ok = TRUE)
  assert_flag(change_any_node)
  assert_flag(sample_k, null.ok = TRUE)
  assert_flag(sparse)
  assert_int(factor_orders, lower = 0)
  assert_int(num_warm_start, lower = 0, upper = num_burn_in)

    	build_bart_machine(    
			X = X, 
			y = y, 
			Xy = Xy, 
			num_trees = num_trees,
			num_burn_in = num_burn_in, 
			num_samples = num_samples, 
			alpha = alpha,
			beta = beta,
			k = k,
			q = q,
			nu = nu,
			prob_rule_class = prob_rule_class,
			mh_prob_steps = mh_prob_steps,
			debug_log = debug_log,
			run_in_sample = run_in_sample,
			s_sq_y = s_sq_y,
			sig_sq_est = sig_sq_est,
			print_tree_illustrations = print_tree_illustrations, 
			cov_prior_vec = cov_prior_vec,
			interaction_constraints = interaction_constraints,
			use_missing_data = use_missing_data,
			missing_indicators = missing_indicators,
			impute_for_lm = impute_for_lm,
			mem_cache_for_speed = mem_cache_for_speed,
			flush_indices_to_save_RAM = flush_indices_to_save_RAM,
			serialize = serialize,
			seed = seed,
			use_xoshiro = use_xoshiro,
			verbose = verbose,
			num_chains = num_chains,
			dispersed_starts = dispersed_starts,
			thin = thin,
			num_cuts = num_cuts,
			change_any_node = change_any_node,
			sample_k = sample_k,
			num_warm_start = num_warm_start,
			sparse = sparse,
			factor_orders = factor_orders,
			linear_covariates = linear_covariates,
			random_intercepts = random_intercepts,
			censored = censored,
			y_upper = y_upper,
			heteroskedastic = heteroskedastic,
			num_variance_trees = num_variance_trees,
			variance_prior_sd = variance_prior_sd,
			ordinal_link = ordinal_link,
			multiclass_method = multiclass_method,
			class_order = class_order,
			reference_class = reference_class,
			keep_leaf_y_avg = keep_leaf_y_avg,
			response_transform = response_transform,
			quantile = quantile,
			nonparametric_errors = nonparametric_errors,
			error_prior = error_prior,
			soft_splits = soft_splits,
			wait = wait
	   )
}


#' Build BART-CV
#'
#' @description
#' Builds a BART-CV model by cross-validating over a grid of hyperparameter choices.
#' @param X Data frame of predictors. Factors are automatically converted to dummies internally.
#' @param y Vector of response variable. If \code{y} is \code{numeric} or \code{integer}, a BART model for regression is built. If \code{y} is a factor with two levels, a BART model for classification is built.
#' @param Xy A data frame of predictors and the response. The response column must be named ``y''.
#' @param num_trees_cvs Vector of sizes for the sum-of-trees models to cross-validate over.
#' @param k_cvs Vector of choices for the hyperparameter \code{k} to cross-validate over. If \code{NULL} (the default), then it is \code{c(2, 3, 5)} for regression and \code{c(0.5, 1, 2)} for classification: for classification, \code{k} smaller than the default 2 often gives a lower Brier score, and larger values rarely help.
#'   For regression the choice is by default by the out-of-fold RMSE of the posterior mean, which does not see the intervals:
#'   a large \code{k} (5) shrinks \eqn{f(x)} towards the mean and puts the rest into \eqn{\sigma}, so when it is
#'   chosen the credible intervals for \eqn{f(x)} can under-cover (about 0.90 instead of 0.95 in the package's
#'   simulations) while the prediction intervals for new \eqn{y} stay calibrated. The chosen \code{k} is in the
#'   returned model and its \code{cv_stats}; use \code{k_cvs = c(2, 3)} when intervals for \eqn{f(x)} matter.
#'   With \code{sample_k = TRUE} (passed on to \code{\link{bartMachine}}), \code{k} is not cross-validated unless \code{k_cvs} is given. Since version 2.3.0
#'   that is the default for binary classification, so there the grid of \code{k} is used only with \code{sample_k = FALSE} or a given \code{k_cvs}. Multiclass models
#'   keep \code{k} fixed by default, so theirs is always used.
#' @param nu_q_cvs Only for regression. List of vectors containing (\code{nu}, \code{q}) ordered pair choices to cross-validate over. If \code{NULL}, then it defaults to the three values \code{list(c(3, 0.9), c(3, 0.99), c(10, 0.75))}.
#' @param k_folds Number of folds for cross-validation
#' @param folds_vec An integer vector of indices specifying which fold each observation belongs to.
#' @param use_xoshiro Ignored, with a warning when \code{TRUE} (see \code{\link{bartMachine}}).
#' @param verbose Prints information about progress of the algorithm to the screen. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#' @param loss_function The out-of-fold loss minimized to choose the hyperparameters. For regression \code{"rmse"} (the default) or \code{"log_density"}, minus the
#'   mean log predictive density of the held-out responses; see the section on the log density. For classification one of
#'   \code{"Brier"} (the default; the Brier score, the mean squared error of the predicted probabilities),
#'   \code{"Log"} (the log loss, the mean negative log-likelihood of the observed classes) or \code{"misclassification"}
#'   (the misclassification rate at \code{prob_rule_class}, as in versions before 1.4.5). Brier and log loss score the
#'   predicted probabilities themselves and rarely tie, while the misclassification rate ignores how far the probabilities
#'   are from the threshold. For regression these three count as not given. For ordinal models (an ordered factor with three or more levels) there
#'   is also \code{"RPS"}, the ranked probability score (Epstein 1969), which is their default when \code{loss_function} is not given: the sum over the cutpoints of the Brier scores
#'   of \eqn{P(y \le k)}{P(y <= k)}. It is a proper score that counts a probability more the farther its level is from the one observed, and with two
#'   levels it is the binary Brier score. \code{"Brier"} and \code{"Log"} are then the multiclass scores, which ignore the order.
#' @param num_chains Optional: the number of MCMC chains of every model built (see \code{\link{bartMachine}}). Default is \code{NULL},
#'   which runs one chain per core.
#' @param dispersed_starts If \code{TRUE}, the MCMC chains of every model built start from trees drawn from the tree prior
#'   (see \code{\link{bartMachine}}). Default is \code{FALSE}.
#' @param thin The thinning of the MCMC chains of every model built, the cross-validation fits and the final fit (see
#'   \code{\link{bartMachine}}). Default is \code{1L} (no thinning).
#' @param alpha_cvs Vector of choices for the root split probability \code{alpha} of the tree prior to cross-validate over
#'   (see \code{alpha} in \code{\link{bartMachine}}: a node at depth \eqn{d} splits with prior probability
#'   \eqn{\alpha(1 + d)^{-\beta}}). Each value must be strictly between 0 and 1. Default is \code{c(0.95)}, the default
#'   \code{alpha}, so that \code{alpha} is not cross-validated. In the package's depth-prior study, \code{alpha = 0.3}
#'   with 200 trees lowered the RMSE in simulations but raised the test RMSE on real data, did worse with 50 trees and
#'   covered \eqn{f(x)} less often, so it is not in the default grid. If \code{alpha_cvs} is \code{NULL} or not given and
#'   \code{alpha} is given through \code{\dots}, that \code{alpha} is used by every model (as before \code{alpha_cvs}
#'   existed); giving both is an error.
#' @param search How to look for the best hyperparameters: \code{"grid"} (the default) tries every combination of the values given, the others search
#'   the ranges of these values: \code{"random"}, \code{"halving"} (successive halving) or \code{"bayesopt"} (Bayesian optimization). See the
#'   section on searches.
#' @param search_budget Only for a search other than \code{"grid"}: its work, in settings whose models are built on all folds with chains of full
#'   length. Default is \code{NULL}, the number of points of the grid that the values given would make (with the default values 18 for regression and
#'   6 for classification).
#' @param cv_chain_share The length of the chains of the models that are only built to compare hyperparameters, as a share of \code{num_burn_in} and
#'   \code{num_samples} (above 0, at most 1, the default). The final model always has chains of full length. In the package's study of the default grids
#'   1/3 changed the held-out error of the model chosen by +0.5\% for regression and -0.3\% for classification, both within a standard error of 0.5 of none,
#'   in a third of the time.
#' @param share_models For regression: whether the pairs of \code{nu} and \code{q} that are compared with the same other hyperparameters share one model per fold. The out-of-fold predictions of the
#'   others are then averages of its draws with weights, the ratios of the priors of \eqn{\sigma^2}, unless fewer than a quarter of the draws or 100 of them would count; such a pair gets models of its own. The errors
#'   are approximations, which in the package's study chose settings as good in half the time. \code{FALSE} builds models for every setting, as versions before 2.2.0 did. Default is \code{TRUE}.
#' @param num_cuts_cvs A list of choices for \code{num_cuts} (see \code{\link{bartMachine}}) to cross-validate over: \code{NULL} for
#'   split values among the nodes' distinct values, or a positive integer for a grid of that many evenly spaced cuts per predictor, e.g.
#'   \code{list(NULL, 100)}. A numeric vector, e.g. \code{c(50, 100)}, is taken as a list without \code{NULL}. Default is \code{list(NULL)},
#'   so that \code{num_cuts} is not cross-validated. The grid of cuts helps most on predictors with long tails or extreme values, where
#'   evenly spaced cuts isolate the extreme rows easily, and in the package's calibration study it cost a few percent of RMSE on some
#'   other data sets. As
#'   \code{num_cuts} is a setting of the whole model, each value adds the work of a whole grid: the grid (or, with \code{search}, the
#'   search with its whole \code{search_budget}) is run once per value, on the same folds. A tie in the out-of-fold error goes to the
#'   earlier value. If \code{num_cuts_cvs} is \code{NULL} or not given and \code{num_cuts} is given through \code{\dots}, that
#'   \code{num_cuts} is used by every model (as before \code{num_cuts_cvs} existed); giving both is an error.
#' @param sample_k_cvs Optional: \code{c(FALSE, TRUE)} compares models whose \code{k} is drawn along with the trees (\code{sample_k = TRUE}, see \code{\link{bartMachine}})
#'   with those of the fixed values in \code{k_cvs}. A drawn \code{k} is one more setting for each combination of the others, not one per value of \code{k_cvs}, as
#'   \code{k} is then only where the draws start (2). Default is \code{NULL}: \code{sample_k} is not cross-validated. One value is the same as giving \code{sample_k}
#'   through \code{\dots}; giving both is an error. Not for multiclass models.
#' @param sparse_cvs Optional: \code{c(TRUE, FALSE)} compares models with and without the sparse prior on the split probabilities (\code{sparse}, see
#'   \code{\link{bartMachine}}), which doubles the grid. Default is \code{NULL}: every model has the default of \code{sparse}, or the one given through \code{\dots};
#'   giving both is an error. As with \code{num_cuts_cvs}, a \code{search} is run with its whole budget for each combination of \code{num_cuts}, \code{sample_k} and
#'   \code{sparse}, and a tie goes to the earlier value. Not for multiclass models.
#' @param heteroskedastic_cvs Only for regression, and optional: \code{c(FALSE, TRUE)} compares models with a constant variance of the noise with those of
#'   \code{heteroskedastic = TRUE} (see \code{\link{bartMachine}}), whose variance depends on the predictors. The latter have no prior on \eqn{\sigma^2}, so they are tried
#'   with the first pair of \code{nu_q_cvs} only, and the values in \code{cv_stats} mean nothing for them. If \code{loss_function} is not given it is then
#'   \code{"log_density"}, as the RMSE cannot tell whether the variance is modelled well. Default is \code{NULL}: \code{heteroskedastic} is not cross-validated. One value is
#'   the same as giving \code{heteroskedastic} through \code{\dots}; giving both is an error. \code{num_variance_trees} and \code{variance_prior_sd} in \code{\dots} are used by
#'   the heteroskedastic models.
#' @param wait If \code{FALSE}, the function returns at once, and the cross-validation and then the model with the best setting run in the background: see
#'   \code{\link{bart_machine_progress}}.
#' @param \dots Additional arguments to be passed to \code{bartMachine}.
#'
#' @section The default grids:
#' For bartMachine >= 2.0 the default grids were compared with over 3,000 others of at most the same size, on 31 simulated and real
#' problems (\code{calibration/cv_grid_study} in the package's repository). With them the held-out error (RMSE or Brier score) was on average
#' 7.2\% (regression) and 4.1\% (classification) above that of the best hyperparameters, which cannot be known in practice; with the
#' defaults of \code{\link{bartMachine}}, without cross-validation, it was 8.8\% and 4.5\%. Grids with 2.5 times as many points
#' gained at most 0.3 points, and no other grid of the same size did better on problems that were not used to choose it. What limits the
#' choice is the noise of the out-of-fold error: for regression, two splits of one data set chose the same point in 17\% of the cases.
#' For classification, \code{k} above 2 made the credible intervals for \eqn{f(x)} too narrow; for regression see \code{k_cvs}.
#'
#' @section The log density as the loss:
#' The RMSE judges the predicted mean only. With \code{loss_function = "log_density"} a setting is judged by the mean of
#' \eqn{\log p(y_i \mid x_i)}{log p(y_i | x_i)} over the observations, where \eqn{p} is the posterior predictive density of the model of the other folds, averaged over its draws. It
#' rewards a predictive distribution that is neither too narrow nor too wide where the response turns out to be, so it also sees \code{nu}, \code{q} and whether the noise
#' varies. It is the number of \code{\link{log_predictive_density}} for the same folds, seed and settings, but for pairs of \code{nu} and \code{q} that share
#' models (\code{share_models}), and is always on the scale of \code{y}, also with \code{response_transform = "log"}. The larger the density the better, so \code{oos_error} in
#' \code{cv_stats} is its negative, which can have any sign and changes by a constant with the units of \code{y}. \code{"\% diff with lowest"} therefore compares the exponentials
#' of these numbers: 2 means that the best setting gives the held-out responses a density that is 2\% higher (as a geometric mean).
#' It cannot see credible intervals for \eqn{f(x)} that are too narrow, for which see \code{k_cvs}: no score of \eqn{y} does.
#'
#' In a study on 29 simulated and real problems (\code{calibration/cv_log_density} in the package's repository) among models with a constant variance it chose no better ones than the
#' RMSE. With \code{heteroskedastic_cvs = c(FALSE, TRUE)} it took the heteroskedastic model nearly always where the noise varied clearly and in 1\% of the cases where it was constant, and the
#' prediction intervals covered better where the noise was high. The predicted mean can get worse or better: where a small group of rows has responses far from
#' the rest, the heteroskedastic model can explain them by a large noise variance instead of a jump of the mean, and then gives them little weight. At the same settings its held-out RMSE was
#' about 20\% to 25\% higher on 2 of 10 real data sets and 29\% lower on another: compare the RMSE of both kinds of model, for example with \code{\link{k_fold_cv}}, when the mean matters.
#'
#' @section Ordinal models:
#' An ordered factor with three or more levels is cross-validated over \code{num_trees_cvs}, \code{k_cvs}, \code{alpha_cvs} and \code{num_cuts_cvs} by the
#' out-of-fold class probabilities, on a grid or by a search. The default of \code{k_cvs} is \code{c(0.5, 1, 2)}; with
#' \code{ordinal_link = "cloglog"} (given in \code{\dots}), whose prior has no \code{k}, it is not cross-validated. Every model has \code{num_chains} chains (by
#' default one per core). With \code{linear_covariates} or \code{random_intercepts} (in \code{\dots}) every fold's model has them too; a group without records
#' among a fold's training rows gets the intercept 0 there, as a new group does in \code{predict}.
#'
#' @section Searches instead of a grid:
#' With \code{search} other than \code{"grid"}, the smallest and the largest value of \code{k_cvs}, \code{num_trees_cvs}, \code{alpha_cvs} and of
#' \code{nu} and of \code{q} in \code{nu_q_cvs} are the ends of ranges, and any value between them can be tried (\code{k}, \code{nu}, \code{1 - q} and the number of trees
#' evenly on the log scale, \code{alpha} evenly). A hyperparameter with one value is fixed.
#' \describe{
#'   \item{\code{"random"}}{\code{search_budget} settings drawn at random, but evenly over the ranges (Bergstra and Bengio 2012).}
#'   \item{\code{"halving"}}{About three times as many random settings, first with chains of 1/9 of the length; the best third of them with
#'     1/3 of the length, and the best third of those with the full length. Each of the three rounds is a third of the work (Jamieson and Talwalkar 2016).}
#'   \item{\code{"bayesopt"}}{A third of the settings at random, the others three at a time where a Gaussian process fitted to the
#'     errors so far expects the largest improvement (Jones, Schonlau and Welch 1998).}
#' }
#' All choose the setting with the smallest out-of-fold error among those whose chains had their full length, by the same loss as the grid. With a
#' \code{seed} they are reproducible.
#'
#' Replayed on the study described above, with the same work as the default grid: within the ranges of the default values no search chose better models than the grid,
#' as the noise of the out-of-fold error limits the choice. What helps is to search more widely. When \code{alpha} and \code{beta} of the tree prior and more values of \code{k} and the number of trees could vary too, the
#' held-out error above that of the best hyperparameters fell from 7.2\% with the default grid to 6.8\% (random), 6.5\% (halving) and 6.3\% (Bayesian) for regression, and from
#' 4.1\% to 3.8\%, 3.0\% and 3.7\% for classification with a budget of 6. So give \code{alpha_cvs} a range too, e.g. \code{alpha_cvs = c(0.5, 0.95)}, when you use a search.
#'
#' @return
#' Returns an object of class ``bartMachine'' with the set of hyperparameters chosen via cross-validation. We also return a matrix ``cv_stats''
#' which contains the out-of-sample error (the RMSE or the negated log density for regression, the \code{loss_function} for classification) for each hyperparameter set tried
#' (its column \code{alpha} is the tree prior's \code{alpha} of that set; when \code{num_cuts_cvs} is not the default, a last column
#' \code{num_cuts} gives the set's \code{num_cuts}, \code{NA} for the nodes' distinct values, and with two values of \code{sample_k_cvs}, \code{sparse_cvs} or \code{heteroskedastic_cvs}
#' columns \code{sample_k}, \code{sparse} and \code{heteroskedastic}, 1 or 0, follow; \code{cv_trials} then has them too),
#' ``cv_trials'' (for a \code{search} other than \code{"grid"} only), a data frame with every trial in the order in which they were made: the hyperparameters, the
#' \code{share} of the chain length that was used, the error and the round,
#' ``cv_loss_function'' which names that error, and ``folds'' which gives the fold in which each observation fell across the k-folds.
#'
#' @references
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#'
#' James Bergstra, Yoshua Bengio (2012). Random Search for Hyper-Parameter Optimization. Journal of Machine Learning Research, 13, 281-305.
#'
#' Edward S. Epstein (1969). A Scoring System for Probability Forecasts of Ranked Categories. Journal of Applied Meteorology, 8(6), 985-987.
#'
#' Donald R. Jones, Matthias Schonlau, William J. Welch (1998). Efficient Global Optimization of Expensive Black-Box Functions. Journal of
#' Global Optimization, 13(4), 455-492. \doi{10.1023/A:1008306431147}
#'
#' Kevin Jamieson, Ameet Talwalkar (2016). Non-stochastic Best Arm Identification and Hyperparameter Optimization. Proceedings of the 19th
#' International Conference on Artificial Intelligence and Statistics, PMLR 51, 240-248.
#'
#' @seealso
#' \code{\link{bartMachine}}, \code{\link{bartMachine_multiclass}} (cross-validation of multiclass models)
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function may require significant run-time.
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}} via calling \code{\link{bartMachine}}.
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine_cv = bartMachineCV(X, y)
#' 
#' #information about cross-validated model
#' summary(bart_machine_cv)
#' }
#'
#' @aliases build_bart_machine_cv
#' @export
bartMachineCV = function(X = NULL, y = NULL, Xy = NULL, 
   ...,
   num_trees_cvs = c(50, 200),
   k_cvs = NULL,
   nu_q_cvs = NULL,
   k_folds = 5, 
   folds_vec = NULL,  
   use_xoshiro = FALSE,   
   verbose = FALSE, 
   loss_function = "Brier",
   num_chains = NULL,
   dispersed_starts = FALSE,
   thin = 1L,
   alpha_cvs = c(0.95),
   search = "grid",
   search_budget = NULL,
   cv_chain_share = 1,
   share_models = TRUE,
   num_cuts_cvs = list(NULL),
   sample_k_cvs = NULL,
   sparse_cvs = NULL,
   wait = TRUE){
  more = accept_old_names(list(...), pass_on = TRUE)
  do.call(build_bart_machine_cv, c(list(X = X, y = y, Xy = Xy, num_trees_cvs = num_trees_cvs, k_cvs = k_cvs, nu_q_cvs = nu_q_cvs,
	   k_folds = k_folds, folds_vec = folds_vec, use_xoshiro = use_xoshiro, verbose = verbose,
	   num_chains = num_chains, dispersed_starts = dispersed_starts, thin = thin, search = search, search_budget = search_budget,
	   cv_chain_share = cv_chain_share, share_models = share_models, sample_k_cvs = sample_k_cvs, sparse_cvs = sparse_cvs, wait = wait),
	   #not given: an alpha given through ... is then used (see resolve_alpha_cvs)
	   if (missing(alpha_cvs)) list(alpha_cvs = NULL) else list(alpha_cvs = alpha_cvs),
	   #likewise num_cuts (see resolve_num_cuts_cvs)
	   if (missing(num_cuts_cvs)) list(num_cuts_cvs = NULL) else list(num_cuts_cvs = num_cuts_cvs),
	   #not given: its default depends on the response
	   if (missing(loss_function)) NULL else list(loss_function = loss_function), more))
}
