#' Build a BART Model
#'
#' @description
#' Builds a BART model for regression or classification.
#' @param X Data frame of predictors. Factors are automatically converted to dummies internally.
#' @param y Vector of response variable. If \code{y} is \code{numeric} or \code{integer}, a BART model for regression is built. If \code{y} is a factor with two levels, a BART model for classification is built.
#' @param Xy A data frame of predictors and the response. The response column must be named ``y''.
#' @param num_trees The number of trees to be grown in the sum-of-trees model.
#' @param num_burn_in Number of MCMC samples to be discarded as ``burn-in''. Large or sparse problems may need many more
#'   than the default; see the section ``Length of the burn-in'' below.
#' @param num_samples Number of MCMC samples to draw from the posterior distribution of \eqn{\hat{f}(x)}.
#' @param alpha Base hyperparameter in tree prior for whether a node is nonterminal or not.
#' @param beta Power hyperparameter in tree prior for whether a node is nonterminal or not.
#' @param k For regression, \code{k} determines the prior probability that \eqn{E(Y|X)} is contained in the interval \eqn{(y_{min}, y_{max})}, based on a normal distribution. For example, when \eqn{k=2}, the prior probability is 95\%. For classification, \code{k} determines the prior probability that \eqn{E(Y|X)} is between \eqn{(-3,3)}. Note that a larger value of \code{k} results in more shrinkage and a more conservative fit.
#' @param q Quantile of the prior on the error variance at which the data-based estimate is placed. Note that the larger the value of \code{q}, the more aggressive the fit as you are placing more prior weight on values lower than the data-based estimate. Not used for classification.
#' @param nu Degrees of freedom for the inverse \eqn{\chi^2} prior. Not used for classification.
#' @param prob_rule_class Threshold for classification. Any observation with a conditional probability greater than \code{prob_class_rule} is assigned the ``positive'' outcome. Note that the first level of the response is treated as the ``positive'' outcome and the second is treated as the ``negative'' outcome.
#' @param mh_prob_steps Vector of prior probabilities for proposing changes to the tree structures: (GROW, PRUNE, CHANGE)
#' @param debug_log Ignored (with a warning when \code{TRUE}): the Java engine of 1.x wrote a log file with it.
#' @param run_in_sample If TRUE, in-sample statistics such as \eqn{\hat{f}(x)}, Pseudo-\eqn{R^2}, and RMSE are computed. Setting this to FALSE when not needed can decrease computation time.
#' @param s_sq_y If ``mse'', a data-based estimated of the error variance is computed as the MSE from ordinary least squares regression. If ``var''., the data-based estimate is computed as the variance of the response. Not used in classification.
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
#' @param verbose Prints information about progress of the algorithm to the screen.
#' @param num_chains Optional: the number of independent MCMC (Gibbs) chains. Default is \code{NULL}, which runs one chain per core
#'   (see \code{\link{set_bart_machine_num_cores}}), as in earlier versions. Otherwise \code{num_chains} chains are run on the
#'   cores, at most one chain per core at a time. Each chain has its own burn-in of \code{num_burn_in} samples and draws
#'   \code{num_samples / num_chains} (rounded up) samples after burn-in. A chain's seed (see \code{seed}),
#'   burn-in and samples depend only on \code{num_chains} and its index, so with a \code{seed} and \code{num_chains} the model
#'   is the same for any number of cores. More chains than cores take longer (every chain repeats the burn-in), fewer chains than
#'   cores leave cores idle during model construction. For large training sets, see the section
#'   ``Number of chains for large training sets'' below.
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
#'   predictors: in our benchmarks a 100-cut grid gave 1.6 times lower
#'   RMSE on a dataset with heavy-tailed predictors (\code{cpu}) and 7\% lower on one classification dataset, but was 4--8\%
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
#'   inverse gamma with shape 3 and rate \eqn{1/m} for classification and \eqn{\widehat{Var}(y)/(2m)}{Var(y)/(2m)} for regression (with \eqn{y} scaled to a range of 1), as in the
#'   package stochtree, where \eqn{m} is \code{num_trees}. The draws are in \code{fit$ks}, a matrix like \code{fit$sigsqs}; \code{summary} gives their mean, and
#'   \code{\link{bart_machine_convergence_diagnostics}} how well they mix, which is often not very well, although the predictions do. Default is \code{FALSE}: \code{k} is fixed.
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
#'   in \code{cov_prior_vec} are then the prior means of the probabilities. The prior of the concentration is that of the package BART. With hundreds of predictors use a longer burn-in (e.g. 1000). Default is \code{FALSE}.
#'
#' @param factor_orders How splits treat a factor (or character column) with more than two levels. By default (0) every level is a dummy variable, so a split separates one level from the others. With a number such as 30, the
#'   factor becomes that many numeric predictors, \code{<factor>_order_1}, ..., each with the levels in a random order, so a split sends two random subsets of the levels to the two sides, similar to the package flexBART. This helps
#'   when levels behave alike and there are many of them: in the package's simulations with 200 levels the RMSE of the fit was about 40\% lower, with 50 levels and 500 records 18\% to 42\%, and with 10 levels it
#'   made little difference. Together these predictors are chosen as often as one numeric predictor. The orders depend only on the names of the factor and of its levels, and levels that are only in new data have a place in them too.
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
#'   \item{y}{The values of the response for the training data.}
#'   \item{y_levels}{The levels of the response (for classification only).}
#'   \item{pred_type}{Whether the model was build for regression of classification.}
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
#' J He and PR Hahn. Stochastic Tree Ensembles for Regularized Nonlinear Regression. Journal of the American Statistical
#' Association, 118(541): 551--570, 2023. \doi{10.1080/01621459.2021.1942012}
#'
#' AR Linero. Bayesian Regression Trees for High-Dimensional Prediction and Variable Selection. Journal of the American Statistical
#' Association, 113(522): 626--636, 2018. \doi{10.1080/01621459.2016.1264957}
#'
#' YS Tan, O Ronen, T Saarinen, and B Yu. On the Computational Efficiency of Bayesian Additive Regression
#' Trees: An Asymptotic Analysis. arXiv:2406.19958, 2024. \doi{10.48550/arXiv.2406.19958} (version 1 was titled
#' ``The Computational Curse of Big Data for Bayesian Additive Regression Trees: A Hitting Time Analysis'').
#'
#' @section Number of chains for large training sets:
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
#' longer to build. To compare the chains, see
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
#'
#' Since version 2.2.0, \code{num_warm_start} is often the better remedy: with 5 to 15 iterations that draw every tree from the root down, the RMSE on these two datasets was as low as after the longer
#' burn-in or much lower, and it did not rise on smooth functions.
#'
#' In classification with many records and a rare class (1\% or fewer), the level of the predicted probabilities moves slowly: use more burn-in iterations and samples, and look
#' at \code{\link{bart_machine_convergence_diagnostics}}.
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
#' Adam Kapelner and Justin Bleich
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
    num_samples = 1000, 
    alpha = 0.95,
    beta = 2,
    k = 2,
    q = 0.9,
    nu = 3.0,
    prob_rule_class = 0.5,
    mh_prob_steps = c(2.5, 2.5, 4) / 9, #only the first two matter
    debug_log = FALSE,
    run_in_sample = TRUE,
    s_sq_y = "mse", # "mse" or "var"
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
    verbose = TRUE,
	num_chains = NULL,
	dispersed_starts = FALSE,
	thin = 1L,
	num_cuts = NULL,
	change_any_node = FALSE,
	sample_k = FALSE,
	num_warm_start = 0L,
	sparse = FALSE,
	factor_orders = 0L,
		...,
		num_iterations_after_burn_in){ #the old name of num_samples: bartXViz looks for it in the list of arguments
  accept_old_names(c(list(...), if (!missing(num_iterations_after_burn_in)) list(num_iterations_after_burn_in = num_iterations_after_burn_in)))
  # Validate arguments
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_data_frame(Xy, null.ok = TRUE)
  assert_int(num_trees, lower = 1)
  assert_int(num_burn_in, lower = 0)
  assert_int(num_samples, lower = 1)
  assert_number(alpha, lower = 0, upper = 1)
  assert_number(beta, lower = 0)
  assert_number(k, lower = .Machine$double.eps)
  assert_number(q, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
  assert_number(nu, lower = .Machine$double.eps)
  assert_number(prob_rule_class, lower = 0, upper = 1)
  assert_numeric(mh_prob_steps, len = 3, lower = .Machine$double.eps)
  assert_flag(debug_log)
  assert_flag(run_in_sample)
  assert_choice(s_sq_y, c("mse", "var"))
  assert_number(sig_sq_est, lower = .Machine$double.eps, null.ok = TRUE)
  assert_flag(print_tree_illustrations)
  assert_numeric(cov_prior_vec, lower = .Machine$double.eps, null.ok = TRUE)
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
  assert_flag(sample_k)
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
			factor_orders = factor_orders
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
#'   For regression the choice is by the out-of-fold RMSE of the posterior mean, which does not see the intervals:
#'   a large \code{k} (5) shrinks \eqn{f(x)} towards the mean and puts the rest into \eqn{\sigma}, so when it is
#'   chosen the credible intervals for \eqn{f(x)} can under-cover (about 0.90 instead of 0.95 in the package's
#'   simulations) while the prediction intervals for new \eqn{y} stay calibrated. The chosen \code{k} is in the
#'   returned model and its \code{cv_stats}; use \code{k_cvs = c(2, 3)} when intervals for \eqn{f(x)} matter.
#'   With \code{sample_k = TRUE} (passed on to \code{\link{bartMachine}}), \code{k} is not cross-validated unless \code{k_cvs} is given.
#' @param nu_q_cvs Only for regression. List of vectors containing (\code{nu}, \code{q}) ordered pair choices to cross-validate over. If \code{NULL}, then it defaults to the three values \code{list(c(3, 0.9), c(3, 0.99), c(10, 0.75))}.
#' @param k_folds Number of folds for cross-validation
#' @param folds_vec An integer vector of indices specifying which fold each observation belongs to.
#' @param use_xoshiro Ignored, with a warning when \code{TRUE} (see \code{\link{bartMachine}}).
#' @param verbose Prints information about progress of the algorithm to the screen.
#' @param loss_function Only for classification: the out-of-fold loss minimized to choose the hyperparameters. One of
#'   \code{"Brier"} (the default; the Brier score, the mean squared error of the predicted probabilities),
#'   \code{"Log"} (the log loss, the mean negative log-likelihood of the observed classes) or \code{"misclassification"}
#'   (the misclassification rate at \code{prob_rule_class}, as in versions before 1.4.5). Brier and log loss score the
#'   predicted probabilities themselves and rarely tie, while the misclassification rate ignores how far the probabilities
#'   are from the threshold. Regression always uses the out-of-fold RMSE.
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
#' which contains the out-of-sample error (RMSE for regression, the \code{loss_function} for classification) for each hyperparameter set tried
#' (its last column, \code{alpha}, is the tree prior's \code{alpha} of that set),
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
#' Donald R. Jones, Matthias Schonlau, William J. Welch (1998). Efficient Global Optimization of Expensive Black-Box Functions. Journal of
#' Global Optimization, 13(4), 455-492. \doi{10.1023/A:1008306431147}
#'
#' Kevin Jamieson, Ameet Talwalkar (2016). Non-stochastic Best Arm Identification and Hyperparameter Optimization. Proceedings of the 19th
#' International Conference on Artificial Intelligence and Statistics, PMLR 51, 240-248.
#'
#' @seealso
#' \code{\link{bartMachine}}
#'
#' @author
#' Adam Kapelner and Justin Bleich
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
   share_models = TRUE){
  more = accept_old_names(list(...), pass_on = TRUE)
  do.call(build_bart_machine_cv, c(list(X = X, y = y, Xy = Xy, num_trees_cvs = num_trees_cvs, k_cvs = k_cvs, nu_q_cvs = nu_q_cvs,
	   k_folds = k_folds, folds_vec = folds_vec, use_xoshiro = use_xoshiro, verbose = verbose, loss_function = loss_function,
	   num_chains = num_chains, dispersed_starts = dispersed_starts, thin = thin, search = search, search_budget = search_budget,
	   cv_chain_share = cv_chain_share, share_models = share_models),
	   #not given: an alpha given through ... is then used (see resolve_alpha_cvs)
	   if (missing(alpha_cvs)) list(alpha_cvs = NULL) else list(alpha_cvs = alpha_cvs), more))
}
