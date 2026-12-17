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
#' @param num_iterations_after_burn_in Number of MCMC samples to draw from the posterior distribution of \eqn{\hat{f}(x)}.
#' @param alpha Base hyperparameter in tree prior for whether a node is nonterminal or not.
#' @param beta Power hyperparameter in tree prior for whether a node is nonterminal or not.
#' @param k For regression, \code{k} determines the prior probability that \eqn{E(Y|X)} is contained in the interval \eqn{(y_{min}, y_{max})}, based on a normal distribution. For example, when \eqn{k=2}, the prior probability is 95\%. For classification, \code{k} determines the prior probability that \eqn{E(Y|X)} is between \eqn{(-3,3)}. Note that a larger value of \code{k} results in more shrinkage and a more conservative fit.
#' @param q Quantile of the prior on the error variance at which the data-based estimate is placed. Note that the larger the value of \code{q}, the more aggressive the fit as you are placing more prior weight on values lower than the data-based estimate. Not used for classification.
#' @param nu Degrees of freedom for the inverse \eqn{\chi^2} prior. Not used for classification.
#' @param prob_rule_class Threshold for classification. Any observation with a conditional probability greater than \code{prob_class_rule} is assigned the ``positive'' outcome. Note that the first level of the response is treated as the ``positive'' outcome and the second is treated as the ``negative'' outcome.
#' @param mh_prob_steps Vector of prior probabilities for proposing changes to the tree structures: (GROW, PRUNE, CHANGE)
#' @param debug_log If TRUE, additional information about the model construction are printed to a file in the working directory.
#' @param run_in_sample If TRUE, in-sample statistics such as \eqn{\hat{f}(x)}, Pseudo-\eqn{R^2}, and RMSE are computed. Setting this to FALSE when not needed can decrease computation time.
#' @param s_sq_y If ``mse'', a data-based estimated of the error variance is computed as the MSE from ordinary least squares regression. If ``var''., the data-based estimate is computed as the variance of the response. Not used in classification.
#' @param sig_sq_est Pass in an estimate of the maximum sig_sq of the model, on the scale of the response (as the \code{sig_sq_est} of a built model is). It is then used instead of the estimate described in \code{s_sq_y} to set the prior on the error variance (before version 1.4.5 it was stored but not used). This is useful to cache somewhere and then pass in during cross-validation since the default method of estimation is a linear model. In large dimensions, linear model estimation is slow. Not used in classification.
#' @param print_tree_illustrations For every Gibbs iteration, print out an illustration of the trees side-by-side. This is excruciatingly SLOW!
#' @param cov_prior_vec Vector assigning relative weights to how often a particular variable should be proposed as a candidate for a split. The vector is internally normalized so that the weights sum to 1. Note that the length of this vector must equal the length of the design matrix after dummification and augmentation of indicators of missingness (if used). To see what the dummified matrix looks like, use \code{\link{dummify_data}}. See Bleich et al. (2014) for more details on when this feature is most appropriate.
#' @param interaction_constraints A list of vectors indicating where the vectors are sets of elements allowed to interact with one another. The elements in each
#'   vector correspond to features in the data frame \code{X} specified by either the column number as a numeric value or the column
#'   name as a string e.g. \code{list(c(1, 2), c("nox", "rm"))}. The elements of the vectors can be reused among components for any
#'   level of interaction complexity you wish. Default is \code{NULL} which corresponds to the vanilla modeling procedure where
#'   all interactions are legal. For a pure generalized added model, use \code{as.list(seq(1 : p))} where \code{p}
#'   is the number of columns in the design matrix \code{X}.
#' @param use_missing_data If TRUE, the missing data feature is used to automatically handle missing data without imputation. See Kapelner and Bleich (2015) for details.
#'   It helps most when whether a value is missing carries information about the response. When values go missing because of
#'   their own size (self-masking), mean imputation does nearly as well, since the trees can split off the imputed value; in
#'   the package's benchmarks the two were within about 2\%. Imputations that fill in varying values, such as missForest,
#'   lose that signal, and there the native handling is better (Kapelner and Bleich 2015).
#' @param covariates_to_permute Private argument for \code{\link{cov_importance_test}}. Not needed by user.
#' @param num_rand_samps_in_library Deprecated and ignored (with a warning if set); it will be removed in bartMachine >= 2.0. Before 1.4.5,
#'   this many draws from the Standard Normal and \eqn{\chi^2} distributions were made in R before building the model and the MCMC
#'   steps picked from these tables; the draws are now made directly from the Java random number generators.
#' @param use_missing_data_dummies_as_covars If TRUE, additional indicator variables for whether or not an observation in a particular column is missing are included. See Kapelner and Bleich (2015) for details.
#' @param replace_missing_data_with_x_j_bar Deprecated: it will be removed in bartMachine >= 2.0, and setting it to TRUE warns once per
#'   R session. If TRUE, missing entries in \code{X}, and in new data at prediction, are replaced with the training column's average
#'   value or modal category. We recommend \code{use_missing_data = TRUE} instead.
#' @param impute_missingness_with_rf_impute Deprecated: it will be removed in bartMachine >= 2.0, and setting it to TRUE warns once per
#'   R session. If TRUE, the columns with missing entries are imputed with \code{rfImpute} from the \pkg{randomForest} package
#'   and added to the predictors as columns named \code{<column>_imp}, next to the original columns (so it is used with
#'   \code{use_missing_data = TRUE}); new data are imputed with \pkg{missForest} at prediction. We recommend \code{use_missing_data = TRUE} alone instead.
#' @param impute_missingness_with_x_j_bar_for_lm If TRUE, when computing the data-based estimate of \eqn{\sigma^2}, missing entries are imputed with average value or modal category.
#' @param mem_cache_for_speed Speed enhancement that caches the predictors and the split values that are available at each node for selecting new rules. If the number
#'   of predictors is large, the memory requirements become large. We recommend keeping this on (default) and turning it off if you experience out-of-memory errors.
#'   bartMachine >= 2.0 keeps this argument (see the section ``bartMachine >= 2.0'' below).
#' @param flush_indices_to_save_RAM Setting this flag to \code{TRUE} saves memory with the downside that you cannot use the functions \code{node_prediction_training_data_indices} nor \code{get_projection_weights}.
#'   bartMachine >= 2.0 is planned to keep no training rows in its stored trees and to give these two functions for every model, so the
#'   argument will no longer be needed there; it will be accepted without a warning (see the section ``bartMachine >= 2.0'' below).
#' @param serialize Setting this option to \code{TRUE} will allow serialization of bartMachine objects which allows for persistence between
#'   R sessions if the object is saved and reloaded. Note that serialized objects can take up a large amount of memory.
#'   Thus, the default is \code{FALSE}. bartMachine >= 2.0 keeps this argument, but it cannot read the Java objects that
#'   bartMachine 1.x saves: use \code{\link{bart_machine_export}} to keep a model for bartMachine >= 2.0 (see the section
#'   ``bartMachine >= 2.0'' below).
#' @param seed Optional: sets the seed of the Java random number generators. Default is \code{NULL}, which seeds them randomly.
#'   Gibbs chain \eqn{t} is seeded with \code{seed} + \eqn{t - 1} on the thread that runs it, and the model's
#'   later draws (prediction intervals and the permutation and cross-validation builds of \code{var_selection_by_permute},
#'   \code{cov_importance_test} and \code{k_fold_cv} for regression) use generators derived from \code{seed}, so results are reproducible
#'   for any number of cores. By default there is one chain per core, so results differ between numbers of cores, as each chain
#'   has its own burn-in; set \code{num_chains} to get the same results whatever the number of cores.
#'   The seed of R's generator is not set; R's generator is only used by the few steps done in R (e.g. the \code{rfImpute}
#'   imputation of \code{impute_missingness_with_rf_impute} and the folds of \code{\link{bartMachineCV}}), so call
#'   \code{set.seed()} as well for these.
#' @param use_xoshiro if TRUE, use the Xoshiro256PlusPlus random number generator; if FALSE, use the legacy MersenneTwister
#'   random number generator (default is FALSE). bartMachine >= 2.0 ignores this argument, as its C++ engine has a single
#'   random number generator: setting it to \code{TRUE} gives a warning saying so, once per R session (see the section
#'   ``bartMachine >= 2.0'' below).
#' @param verbose Prints information about progress of the algorithm to the screen.
#' @param num_chains Optional: the number of independent MCMC (Gibbs) chains. Default is \code{NULL}, which runs one chain per core
#'   (see \code{\link{set_bart_machine_num_cores}}), as in earlier versions. Otherwise \code{num_chains} chains are run on the
#'   cores, at most one chain per core at a time. Each chain has its own burn-in of \code{num_burn_in} samples and draws
#'   \code{num_iterations_after_burn_in / num_chains} (rounded up) samples after burn-in. A chain's seed (see \code{seed}),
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
#'   the last of them, so it runs \code{k} times its share of \code{num_iterations_after_burn_in} sweeps after burn-in.
#'   \code{num_iterations_after_burn_in} is still the number of draws kept (over all chains) and the burn-in is unaffected. Thinning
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
#' @return
#' Returns an object of class ``bartMachine''. The ``bartMachine'' object contains a list of the following components:
#' 
#'   \item{java_bart_machine}{A pointer to the BART Java object.}
#'   \item{train_data_features}{The names of the variables used in the training data.}
#'   \item{training_data_features_with_missing_features.}{The names of the variables used in the training data. If \code{use_missing_data_dummies_as_covars = TRUE}, this also includes dummies for any predictors that contain at least one missing entry (named ``M_<feature>'').}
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
#' \code{num_chains} and keep \code{num_iterations_after_burn_in}, which is the total number of draws over all chains.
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
#' @section bartMachine >= 2.0:
#' bartMachine 1.4.5 is the last release with the Java engine; bartMachine >= 2.0 replaces it with a C++ engine and no
#' longer needs Java, rJava or the JVM. What changes for the settings of 1.x:
#' \itemize{
#'   \item \code{options(java.parameters = ...)} is still required in every 1.x release, before the package is loaded (see
#'     the README). bartMachine >= 2.0 does not need it: memory is managed by R, and a \code{java.parameters} option that is
#'     set is ignored silently.
#'   \item \code{use_xoshiro} and the option \code{bartMachine.use_gpu} (the GPU path for prediction, see the README) are
#'     ignored by bartMachine >= 2.0, which has one random number generator and no GPU support. In this version they still work, and
#'     setting either to a value other than its default (\code{use_xoshiro = TRUE}, \code{options(bartMachine.use_gpu = FALSE)})
#'     gives a warning once per R session. The models the package builds from a model of yours (in \code{\link{k_fold_cv}},
#'     \code{\link{var_selection_by_permute}}, \code{\link{cov_importance_test}} and so on) do not repeat it.
#'   \item \code{replace_missing_data_with_x_j_bar} and \code{impute_missingness_with_rf_impute}, the imputation
#'     alternatives to the native missing-data method, are deprecated and will be removed in bartMachine >= 2.0: use
#'     \code{use_missing_data = TRUE}. In this version they still work, and setting either to TRUE gives a warning once
#'     per R session, as above. \pkg{randomForest} and \pkg{missForest}, which only
#'     \code{impute_missingness_with_rf_impute} uses, will no longer be imported by bartMachine >= 2.0.
#'   \item \code{mem_cache_for_speed}, \code{flush_indices_to_save_RAM} and \code{serialize} are kept, without a warning.
#'   \item Models saved with \code{serialize = TRUE} by 1.x cannot be read by bartMachine >= 2.0; \code{\link{bart_machine_export}}
#'     writes a model to a portable file that bartMachine >= 2.0 is planned to import.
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
#' \code{num_burn_in} \eqn{+} \code{num_iterations_after_burn_in / bart_machine_num_cores}. If \code{num_chains} is set,
#' \code{num_chains} chains of size \code{num_burn_in} \eqn{+} \code{num_iterations_after_burn_in / num_chains} are run on the cores instead.
#'
#' Each model's Java objects are freed only after R garbage collects the model object, and R's garbage collector does
#' not see Java's memory. So that building many models (for instance in a loop) does not run Java out of memory, R's
#' garbage collector is run before a model is built whenever the Java heap is at least half full. The option
#' \code{bartMachine.gc_java_heap_fraction} (default \code{0.5}) sets that fraction; use
#' \code{options(bartMachine.gc_java_heap_fraction = 0)} to garbage collect before every model is built, as
#' versions before 1.4.4 did, or \code{1} to never do it.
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
#' num_iterations_after_burn_in = 1000)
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
    num_iterations_after_burn_in = 1000, 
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
    covariates_to_permute = NULL, #PRIVATE
    num_rand_samps_in_library = 10000, #DEPRECATED in 1.4.5 and ignored (the draws are made directly in Java); removed in bartMachine >= 2.0
    use_missing_data_dummies_as_covars = FALSE,
    replace_missing_data_with_x_j_bar = FALSE,
    impute_missingness_with_rf_impute = FALSE,
    impute_missingness_with_x_j_bar_for_lm = TRUE,
    mem_cache_for_speed = TRUE,
	flush_indices_to_save_RAM = TRUE,
	serialize = FALSE,
	seed = NULL,
	use_xoshiro = FALSE,
    verbose = TRUE,
	num_chains = NULL,
	dispersed_starts = FALSE,
	thin = 1L,
	num_cuts = NULL
    	){
  # Validate arguments
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_data_frame(Xy, null.ok = TRUE)
  assert_int(num_trees, lower = 1)
  assert_int(num_burn_in, lower = 0)
  assert_int(num_iterations_after_burn_in, lower = 1)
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
  if (!missing(num_rand_samps_in_library)){
    warn_num_rand_samps_in_library_deprecated()
  }
  assert_flag(use_missing_data_dummies_as_covars)
  assert_flag(replace_missing_data_with_x_j_bar)
  assert_flag(impute_missingness_with_rf_impute)
  assert_flag(impute_missingness_with_x_j_bar_for_lm)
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

    	build_bart_machine(    
			X = X, 
			y = y, 
			Xy = Xy, 
			num_trees = num_trees,
			num_burn_in = num_burn_in, 
			num_iterations_after_burn_in = num_iterations_after_burn_in, 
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
			covariates_to_permute = covariates_to_permute, 
			use_missing_data_dummies_as_covars = use_missing_data_dummies_as_covars,
			replace_missing_data_with_x_j_bar = replace_missing_data_with_x_j_bar,
			impute_missingness_with_rf_impute = impute_missingness_with_rf_impute,
			impute_missingness_with_x_j_bar_for_lm = impute_missingness_with_x_j_bar_for_lm,
			mem_cache_for_speed = mem_cache_for_speed,
			flush_indices_to_save_RAM = flush_indices_to_save_RAM,
			serialize = serialize,
			seed = seed,
			use_xoshiro = use_xoshiro,
			verbose = verbose,
			num_chains = num_chains,
			dispersed_starts = dispersed_starts,
			thin = thin,
			num_cuts = num_cuts
	   )
}


#' Build BART-CV
#'
#' @description
#' Builds a BART-CV model by cross-validating over a grid of hyperparameter choices.
#' @param X Data frame of predictors. Factors are automatically converted to dummies internally.
#' @param y Vector of response variable. If \code{y} is \code{numeric} or \code{integer}, a BART model for regression is built. If \code{y} is a factor with two levels, a BART model for classification is built.
#' @param Xy A data frame of predictors and the response. The response column must be named ``y''.
#' @param num_tree_cvs Vector of sizes for the sum-of-trees models to cross-validate over.
#' @param k_cvs Vector of choices for the hyperparameter \code{k} to cross-validate over. If \code{NULL} (the default), then it is \code{c(2, 3, 5)} for regression and \code{c(0.5, 1, 2)} for classification: for classification, \code{k} smaller than the default 2 often gives a lower Brier score, and larger values rarely help.
#'   For regression the choice is by the out-of-fold RMSE of the posterior mean, which does not see the intervals:
#'   a large \code{k} (5) shrinks \eqn{f(x)} towards the mean and puts the rest into \eqn{\sigma}, so when it is
#'   chosen the credible intervals for \eqn{f(x)} can under-cover (about 0.90 instead of 0.95 in the package's
#'   simulations) while the prediction intervals for new \eqn{y} stay calibrated. The chosen \code{k} is in the
#'   returned model and its \code{cv_stats}; use \code{k_cvs = c(2, 3)} when intervals for \eqn{f(x)} matter.
#' @param nu_q_cvs Only for regression. List of vectors containing (\code{nu}, \code{q}) ordered pair choices to cross-validate over. If \code{NULL}, then it defaults to the three values \code{list(c(3, 0.9), c(3, 0.99), c(10, 0.75))}.
#' @param k_folds Number of folds for cross-validation
#' @param folds_vec An integer vector of indices specifying which fold each observation belongs to.
#' @param use_xoshiro if TRUE, use the Xoshiro256PlusPlus random number generator; if FALSE, use the legacy MersenneTwister
#'   random number generator (default is FALSE). Ignored by bartMachine >= 2.0, with a warning once per R session when set
#'   to \code{TRUE} (see \code{\link{bartMachine}}).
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
#' @param \dots Additional arguments to be passed to \code{bartMachine}.
#'
#' @return
#' Returns an object of class ``bartMachine'' with the set of hyperparameters chosen via cross-validation. We also return a matrix ``cv_stats''
#' which contains the out-of-sample error (RMSE for regression, the \code{loss_function} for classification) for each hyperparameter set tried
#' (its last column, \code{alpha}, is the tree prior's \code{alpha} of that set),
#' ``cv_loss_function'' which names that error, and ``folds'' which gives the fold in which each observation fell across the k-folds.
#'
#' @references
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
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
   num_tree_cvs = c(50, 200),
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
   ...){
  # Validate arguments
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_data_frame(Xy, null.ok = TRUE)
  assert_integerish(num_tree_cvs, lower = 1, min.len = 1)
  assert_numeric(k_cvs, lower = 0, min.len = 1, null.ok = TRUE)
  assert_list(nu_q_cvs, null.ok = TRUE)
  assert_count(k_folds, positive = TRUE)
  assert_integerish(folds_vec, null.ok = TRUE)
  assert_flag(use_xoshiro)
  assert_flag(verbose)
  assert_choice(loss_function, c("Brier", "Log", "misclassification"))
  assert_int(num_chains, lower = 1, null.ok = TRUE)
  assert_flag(dispersed_starts)
  assert_count(thin, positive = TRUE)

  	build_bart_machine_cv(X, y, Xy, 
	   num_tree_cvs,
	   k_cvs,
	   nu_q_cvs,
	   k_folds, 
	   folds_vec, 
       use_xoshiro = use_xoshiro,
	   verbose = verbose,
	   loss_function = loss_function,
	   num_chains = num_chains,
	   dispersed_starts = dispersed_starts,
	   thin = thin,
	   #NULL when not given, so that an alpha given through ... is still used (see resolve_alpha_cvs)
	   alpha_cvs = if (missing(alpha_cvs)) NULL else alpha_cvs,
	   ...)
}
