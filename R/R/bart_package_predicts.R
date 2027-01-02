#S3 predict method
#' Make a prediction on data using a BART object
#'
#' @description
#' Makes a prediction on new data given a fitted BART model for regression or classification.
#' @param object An object of class ``bartMachine''.
#' @param new_data A data frame where each row is an observation to predict. The column names
#'   should be the same as the column names of the training data.
#' @param type Only relevant if the bartMachine model is classification. The type can be ``prob'' which will
#'   return the estimate of \eqn{P(Y = 1)}(the ``positive'' class) or ``class'' which will return the best guess as to the
#'   class of the object, in the original label, based on if the probability estimate is greater
#'   than \code{prob_rule_class}. Default is ``prob.''
#' @param prob_rule_class The rule to determine when the class estimate is \eqn{Y = 1} (the ``positive'' class) based on the probability estimate. This
#'   defaults to what was originally specified in the \code{bart_machine} object.
#' @param verbose Prints out prediction-related messages. Currently in use only for probability predictions to let the user know which class
#'   is being predicted. Default is \code{TRUE}. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#' @param keep_in_memory Whether what this call prepared stays in memory after it: \code{new_data}, its form for the engine (8 bytes per row and predictor), its posterior
#'   draws if they were computed, and the model's trees ready for the next prediction. The next call on the same data is then faster; see the details. The default is \code{TRUE} up to 10,000 rows and
#'   \code{FALSE} above, where the data would take much memory. The results are the same either way.
#' @param summarize_posterior_via For regression: how the posterior draws of a row's prediction become the one number that is returned: \code{"mean"} (the default), \code{"median"} or
#'   \code{"mode"}. See the section ``Mean, median or mode''.
#' @param ... Parameters that are ignored. \code{prob_rule_class}, \code{verbose}, \code{keep_in_memory} and \code{summarize_posterior_via} come after \code{...}, so they must be
#'   given by their full names (since 1.4.5; other packages' arguments such as \code{prob = TRUE} no longer partially match them).
#'
#' @details
#' \code{predict}, \code{\link{calc_credible_intervals}}, \code{\link{calc_prediction_intervals}} and
#' \code{\link{bart_machine_get_posterior}} called with the same model on the same data (equal values) share one evaluation
#' of the posterior, so calling several of them is faster; the results are the same as without it. Only the last data set is kept, and its posterior draws only if there are at most
#' 10^7 of them (80 MB). Nothing needs to be done to manage it.
#'
#' A data set of more than 10,000 rows is not kept: every function then prepares it again, and nothing of it stays in memory after the call. If you call several of these functions on the same
#' large data and have the memory, \code{predict} with \code{keep_in_memory = TRUE} before the others keeps it until the next prediction on other data.
#' \code{keep_in_memory = FALSE} also gives back what earlier predictions of the session left in memory.
#'
#' @section Mean, median or mode:
#' The prediction at a row is a summary of its posterior draws of \eqn{E(y | x)} on the scale of \code{y} (with \code{quantile}, of the draws of the quantile; with
#' \code{response_transform = "log"}, of the draws of \eqn{\exp(f(x) + \sigma^2 / 2)}{exp(f(x) + sigma^2 / 2)}). \code{summarize_posterior_via} chooses it:
#' \describe{
#'   \item{\code{"mean"}}{The posterior mean, which has the smallest expected squared error if it exists.}
#'   \item{\code{"median"}}{The middle draw, or the mean of the two in the middle. A few extreme draws do not move it.}
#'   \item{\code{"mode"}}{The peak of a Gaussian kernel density of the draws: the highest of 512 points, evenly spaced between the 1st and the 99th percentile, with Silverman's bandwidth
#'     \eqn{0.9 \min(sd, IQR / 1.34) S^{-1/5}}{0.9 min(sd, IQR / 1.34) S^(-1/5)} for \eqn{S} draws. (If that grid is coarser than half a bandwidth, as a few draws are extremely far away, draws
#'     at evenly spaced ranks take its place.) It is slower, a fraction of a millisecond to some milliseconds per row, and noisier than the other two.}
#' }
#' For most models the three are close. They differ for models of \code{log(y)} with a noise that varies with the predictors (\code{response_transform = "log"} and
#' \code{heteroskedastic = TRUE}): there the posterior mean of \eqn{\exp(f(x) + \sigma^2(x) / 2)}{exp(f(x) + sigma^2(x) / 2)} does not exist, because the posterior of \eqn{\sigma^2(x)}{sigma^2(x)} has a heavy tail, and the average of
#' the draws can be larger than every response by many orders of magnitude. For any model of \code{log(y)}, \code{"mean"} therefore gives a warning with the number of rows where a few draws rule the average: those where the effective number of
#' draws, \eqn{(\sum D)^2 / \sum D^2}{(sum of D)^2 / (sum of D^2)}, is below 10\% of them, or a draw is infinite. Use the median then. Infinite draws: the median is infinite if half of the draws are, and the mode
#' leaves them out as long as the median is finite.
#'
#' Models for classification, with several classes and with an ordinal response, whose predictions are the posterior means of probabilities, take only \code{"mean"}.
#'
#' @return
#' If regression, a numeric vector of \code{y_hat}, the best guess as to the response: the posterior mean, or what \code{summarize_posterior_via} says (with \code{quantile} of \code{\link{bartMachine}}, of that quantile). If classification and \code{type = ``prob''},
#' a numeric vector of \code{p_hat}, the best guess as to the probability of the response class being  the ''positive'' class. If classification and
#' \code{type = ''class''}, a character vector of the best guess of the response's class labels.
#' For a multiclass model (a factor response with more than two levels, see \code{\link{bartMachine_multiclass}}), \code{type = ``prob''} gives an
#' n x K matrix of class probabilities, with a column per level, and \code{type = ``class''} the most probable level of each row (\code{prob_rule_class} is not used).
#'
#' @seealso
#' \code{\link{bart_predict_for_test_data}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' #Regression example
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' 
#' ##make predictions on the training data
#' y_hat = predict(bart_machine, X)
#' 
#' #Classification example
#' data(iris)
#' iris2 = iris[51 : 150, ] #do not include the third type of flower for this example
#' iris2$Species = factor(iris2$Species)
#' bart_machine = bartMachine(iris2[ ,1:4], iris2$Species)
#' 
#' ##make probability predictions on the training data
#' p_hat = predict(bart_machine, X)
#' 
#' ##make class predictions on test data
#' y_hat_class = predict(bart_machine, X, type = "class")
#' 
#' ##make class predictions on test data conservatively for ''versicolor''
#' y_hat_class_conservative = predict(bart_machine, X, type = "class", prob_rule_class = 0.9)
#' }
#' @export
#prob_rule_class and verbose come after ... so that they are matched only by their full names: other packages pass
#arguments of their own through predict(), e.g. vivid's prob = TRUE, which would partially match prob_rule_class
predict.bartMachine = function(object, new_data, type = "prob", ..., prob_rule_class = NULL, verbose = getOption("bartMachine.verbose", TRUE), keep_in_memory = nrow(new_data) <= 10000,
		summarize_posterior_via = "mean"){
  # Validate arguments
  assert_class(object, "bartMachine")
  assert_data_frame(new_data)
  assert_choice(type, c("prob", "class"))
  assert_number(prob_rule_class, lower = 0, upper = 1, null.ok = TRUE)
  assert_flag(verbose)
  assert_flag(keep_in_memory)
  assert_choice(summarize_posterior_via, POSTERIOR_SUMMARIES)
	asked = !missing(keep_in_memory)
	on.exit(if (!asked) forget_large_prediction_data() else if (keep_in_memory) .bartMachine_pred_cache$asked_for = TRUE else clear_prediction_cache())

	check_model(object, multiclass_ok = TRUE, soft_ok = TRUE)
	if (!identical(object$pred_type, "regression")){
		check_summary_of_probabilities(summarize_posterior_via)
	}
	if (identical(object$pred_type, "multiclass")){
		return(predict_multiclass(object, new_data, type))
	}
	
	if(!(type %in% c("prob", "class"))){
		stop("type must be \"prob\" or \"class\"; it is \"", type, "\".", call. = FALSE)
	}
  
	if (object$pred_type == "ordinal"){ #a matrix of class probabilities, or the most probable classes
		predict_ordinal(object, new_data, type)
	} else if (object$pred_type == "regression"){	
		predicted = summarize_posterior(object, prepare_prediction_data(object, new_data), summarize_posterior_via)
		warn_of_unreliable_means(predicted$num_unreliable, length(predicted$y_hat))
		predicted$y_hat
	} else { ##classification
	    if (type == "prob"){
			if (isTRUE(verbose)){
				cat("predicting probabilities where \"", object$y_levels[1], "\" is considered the target level...\n", sep = "")
			}			
	    	bart_machine_get_posterior_mean(object, new_data, verbose = verbose)$y_hat
	    } else {
	    	labels = bart_machine_get_posterior_mean(object, new_data, verbose = verbose)$y_hat > ifelse(is.null(prob_rule_class), object$prob_rule_class, prob_rule_class)
	      	#return whatever the raw y_levels were
	      	labels_to_y_levels(object, labels)      
	    }
	}	
}

##private function
labels_to_y_levels = function(bart_machine, labels){
	factor(ifelse(labels == TRUE, bart_machine$y_levels[1], bart_machine$y_levels[2]), levels = bart_machine$y_levels)
}

##the last data set predicted on: one model and one data set, in the form the engine takes it, and (if it is not too large)
##its posterior draws. predict(), the interval functions, bart_machine_get_posterior() and the node functions on the same data
##then skip the preprocessing and the evaluation of the trees. The key is the fit's identifier and the data's value
##(identical(), so an equal copy hits and a modified data frame misses), so the cache never keeps a removed model in memory.
.bartMachine_pred_cache <- new.env(parent = emptyenv())

##the largest data set that is kept without being asked for, in rows: the default of predict()'s keep_in_memory. Kept data take 8 bytes per row and predictor, and new_data stays in memory with them
MAX_KEPT_ROWS = 10000

##private function, for on.exit() of the functions that predict: forget a large data set, unless predict(keep_in_memory = TRUE) was asked to keep it
forget_large_prediction_data = function(){
	cache = .bartMachine_pred_cache
	if (!is.null(cache$processed_data) && nrow(cache$processed_data) > MAX_KEPT_ROWS && !isTRUE(cache$asked_for)){
		clear_prediction_cache()
	}
}

##the largest matrix of posterior draws that is kept between calls: 10^7 doubles, 80 MB
MAX_CACHED_DRAWS = 1e7

##private function: forget the cached data and draws, and the unpacked trees that the engine keeps of the last models (UnpackedTrees in src/rcpp_bart.cpp). Predictions afterwards are computed again and are identical. Not
##exported, since results do not depend on the cache: it is for tests, and for timing predictions from scratch.
clear_prediction_cache = function(){
	rm(list = ls(.bartMachine_pred_cache, all.names = TRUE), envir = .bartMachine_pred_cache)
	bart_unpacked_trees_cpp(TRUE)
	invisible(NULL)
}

##private function: the posterior draws (a row per record, a column per kept sample) at prepared data. With
##only_if_cacheable, NULL if there are too many to keep, so that a caller who needs only their means can compute these
##without holding the draws.
posterior_draws = function(bart_machine, processed_data, only_if_cacheable = FALSE){
	cache = .bartMachine_pred_cache
	from_cache = identical(cache$model_id, bart_machine$fit$id) && identical(cache$processed_data, processed_data)
	if (from_cache && !is.null(cache$draws)){
		return(cache$draws)
	}
	num_samples = forest_num_samples(bart_machine$fit$forest)
	cacheable = as.numeric(nrow(processed_data)) * num_samples <= MAX_CACHED_DRAWS
	#with additions to the sampler the engine cannot evaluate the model by itself, so the draws are always made
	if (only_if_cacheable && !cacheable && is.null(bart_machine$additions)){
		return(NULL)
	}
	draws = if (is_soft(bart_machine)) bart_soft_posterior_cpp(bart_machine$fit$forest, processed_data, FALSE, as.integer(bart_machine_num_cores())) else
		if (is.null(bart_machine$additions)) bart_posterior_cpp(bart_machine$fit$forest, processed_data, as.integer(bart_machine_num_cores())) else
		additions_posterior(bart_machine, processed_data)$draws
	if (from_cache && cacheable){
		cache$draws = draws
	}
	draws
}

prepare_prediction_data = function(bart_machine, new_data){
	if (!"data.frame"%in%class(new_data)){		
		stop("\"new_data\" needs to be a data frame with the same column names as the training data.")
	}
	if (isTRUE(bart_machine$imputed_with_rf)){
		stop("This model, imported from bartMachine 1.x, imputed missing values with random forests fitted to the training data, which an imported model does not have, so it cannot predict on new data: rebuild the model.", call. = FALSE)
	}
	clean_data = own_data(new_data)
	if (!bart_machine$use_missing_data && is.null(bart_machine$x_j_bar)){
		if (anyNA(clean_data)){
			nrow_before = nrow(clean_data)
			clean_data = na.omit(clean_data)
			if (nrow_before > nrow(clean_data)){
				warning(nrow_before - nrow(clean_data), " rows omitted due to missing data. Try using the missing data feature in \"build_bart_machine\" to be able to predict on all observations.", call. = FALSE)
			}
		}
	}
	
	if (nrow(clean_data) == 0){
		stop("new_data has no rows to predict.", call. = FALSE)
	}
	
	cache = .bartMachine_pred_cache
	if (identical(cache$model_id, bart_machine$fit$id) && !is.null(cache$raw_data) && identical(cache$raw_data, clean_data)){
		return(cache$processed_data)
	}
	raw_data = clean_data
	groups = NULL
	if (!is.null(bart_machine$additions$group)){ #the column of the random intercepts is not a predictor of the trees
		name = bart_machine$additions$group$name
		if (!(name %in% names(clean_data))){
			stop("The data have no column \"", name, "\" with the groups of the random intercepts.", call. = FALSE)
		}
		groups = group_codes(bart_machine$additions, clean_data[[name]])
		clean_data = without_columns(clean_data, name)
	}
	linear = NULL
	if (!is.null(bart_machine$additions$linear)){ #nor are the linear covariates
		names_linear = bart_machine$additions$linear$names
		if (!all(names_linear %in% names(clean_data))){
			stop("The data lack the linear covariates ", paste(setdiff(names_linear, names(clean_data)), collapse = ", "), ".", call. = FALSE)
		}
		linear = as.matrix(clean_data[, names_linear, drop = FALSE])
		storage.mode(linear) = "double"
		if (!all(is.finite(linear))){
			stop("The linear covariate \"", names_linear[which(colSums(!is.finite(linear)) > 0)[1]], "\" must not have missing or infinite values in new_data: the linear part cannot predict such rows.", #same bits: a count of logicals
				call. = FALSE)
		}
		clean_data = without_columns(clean_data, names_linear)
	}
	
	if (identical(clean_data, bart_machine$X) &&
		!isTRUE(bart_machine$imported)) {
		processed_data = bart_machine$model_matrix_training_data[, 1 : bart_machine$p, drop = FALSE]
	} else {
		processed_data = pre_process_new_data(clean_data, bart_machine)
	}
	
	storage.mode(processed_data) = "double"
	if (!is.null(groups)){
		attr(processed_data, "groups") = groups
	}
	if (!is.null(linear)){
		attr(processed_data, "linear") = linear
	}
	cache$draws = NULL
	cache$asked_for = NULL
	cache$model_id = bart_machine$fit$id
	cache$raw_data = raw_data
	cache$processed_data = processed_data
	processed_data
}

bart_machine_get_posterior_mean = function(bart_machine, new_data, verbose = getOption("bartMachine.verbose", TRUE)){
  # Validate arguments
  assert_class(bart_machine, "bartMachine")
  assert_data_frame(new_data)
  assert_flag(verbose)

	check_model(bart_machine, soft_ok = TRUE)
	new_data = prepare_prediction_data(bart_machine, new_data)
	list(y_hat = posterior_mean(bart_machine, new_data), X = new_data)
}

##the posterior mean at prepared rows. For regression the engine does not need the draws for it and is several times as fast; for classification it averages their
##probabilities, so they are kept for what is asked about these rows next
posterior_mean = function(bart_machine, new_data){
	if (models_log_response(bart_machine)){
		return(summarize_response_mean(bart_machine, new_data, function(draws, rows) bart_draws_mean_cpp(draws), c))
	}
	draws = if (bart_machine$pred_type != "regression" || !is.null(bart_machine$additions)) posterior_draws(bart_machine, new_data, only_if_cacheable = TRUE)
	if (is_soft(bart_machine)){
		drop(bart_soft_posterior_cpp(bart_machine$fit$forest, new_data, TRUE, as.integer(bart_machine_num_cores())))
	} else if (is.null(draws)){
		bart_posterior_mean_cpp(bart_machine$fit$forest, new_data, as.integer(bart_machine_num_cores()))
	} else {
		bart_draws_mean_cpp(draws)
	}
}

##what the posterior draws of a regression can be summarized by (summarize_posterior_via)
POSTERIOR_SUMMARIES = c("mean", "median", "mode")

##private: the predictions of a classification, multiclass or ordinal model are means of probabilities
check_summary_of_probabilities = function(summarize_posterior_via){
	if (summarize_posterior_via != "mean"){
		stop("summarize_posterior_via = \"", summarize_posterior_via, "\" is for regression: the predictions of this model are the posterior means of class probabilities.", call. = FALSE)
	}
}

##private: the predictions of a regression at prepared rows, y_hat, and num_unreliable, how many of them are means that a few draws rule (looked for in models of log(y) only, whose
##draws of E(y | x) have a heavy tail; 0 for others)
summarize_posterior = function(bart_machine, processed_data, summarize_posterior_via){
	num_cores = as.integer(bart_machine_num_cores())
	num_unreliable = 0L
	by_mean = summarize_posterior_via == "mean"
	y_hat = if (models_log_response(bart_machine)){
		summarize_response_mean(bart_machine, processed_data, function(draws, rows){
			if (by_mean){
				num_unreliable <<- num_unreliable + bart_unreliable_means_cpp(draws, num_cores)
				bart_draws_mean_cpp(draws)
			} else {
				bart_summarize_draws_cpp(draws, NULL, NULL, summarize_posterior_via, num_cores)
			}
		}, c)
	} else if (by_mean){
		posterior_mean(bart_machine, processed_data)
	} else {
		#NULL if there are too many draws to keep: then the engine evaluates the trees for a few rows at a time, which it cannot for soft splits
		draws = posterior_draws(bart_machine, processed_data, only_if_cacheable = !is_soft(bart_machine))
		bart_summarize_draws_cpp(draws, bart_machine$fit$forest, processed_data, summarize_posterior_via, num_cores)
	}
	list(y_hat = y_hat, num_unreliable = num_unreliable)
}

##private: one warning per call of the user's
warn_of_unreliable_means = function(num_unreliable, num_rows){
	if (num_unreliable > 0){
		warning(bart_unreliable_means_warning_cpp(num_unreliable, num_rows), call. = FALSE)
	}
}

##utility function for predicting when test outcomes are known
#' Predict for Test Data with Known Outcomes
#'
#' @description
#' Utility wrapper function for computing out-of-sample metrics for a BART model when the test set outcomes are known.
#' @param bart_machine An object of class ``bartMachine''.
#' @param new_data Data frame for test data containing rows at which predictions are to be made. Colnames should match that of the training data.
#' @param new_y Actual outcomes for test data.
#' @param prob_rule_class Threshold for classification.
#' @param verbose If TRUE, prints prediction-related messages. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#' @param summarize_posterior_via For regression: \code{"mean"} (the default), \code{"median"} or \code{"mode"} of the posterior draws as the prediction, as in \code{\link{predict.bartMachine}}. The
#'   errors are those of these predictions.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' For regression models, a list with the following components is returned:
#' 
#'   \item{y_hat}{Predictions (as posterior means, or what \code{summarize_posterior_via} says) for the test observations.}
#'   \item{L1_err}{L1 error for predictions.}
#'   \item{L2_err}{L2 error for predictions.}
#'   \item{rmse}{RMSE for predictions.}
#'
#' For quantile models (\code{quantile} of \code{\link{bartMachine}}), \code{y_hat} is the quantile and the errors are \code{check_loss} (the mean check loss),
#' \code{PseudoR1} (1 minus its ratio to that of the best constant for \code{new_y}) and \code{share_below} (the share of \code{new_y} at most its prediction).
#' 
#' For classification models, a list with the following components is returned:
#' 
#'   \item{y_hat}{Class predictions for the test observations.}
#'   \item{p_hat}{Probability estimates for the test observations.}
#'   \item{confusion_matrix}{A confusion matrix for the test observations.}
#' 
#' %% ...
#'
#' @seealso
#' \code{\link{predict}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 250
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##split into train and test
#' train_X = X[1 : 200, ]
#' test_X = X[201 : 250, ]
#' train_y = y[1 : 200]
#' test_y = y[201 : 250]
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(train_X, train_y)
#' 
#' #explore performance on test data
#' oos_perf = bart_predict_for_test_data(bart_machine, test_X, test_y)
#' print(oos_perf$rmse)
#' }
#' @export
bart_predict_for_test_data = function(bart_machine, new_data, new_y, prob_rule_class = NULL, verbose = getOption("bartMachine.verbose", TRUE), ..., summarize_posterior_via = "mean"){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_data_frame(new_data)
  assert_choice(summarize_posterior_via, POSTERIOR_SUMMARIES)
  assert_atomic_vector(new_y)
  assert_number(prob_rule_class, lower = 0, upper = 1, null.ok = TRUE)
  assert_flag(verbose)

	if (anyNA(new_y) || (is.numeric(new_y) && !all(is.finite(new_y)))){
		stop("new_y must not have missing or infinite values.", call. = FALSE)
	}
	check_model(bart_machine, multiclass_ok = TRUE, soft_ok = TRUE)
	if (!identical(bart_machine$pred_type, "regression")){
		check_summary_of_probabilities(summarize_posterior_via)
	}
	if (identical(bart_machine$pred_type, "multiclass")){
		return(predict_for_test_data_multiclass(bart_machine, new_data, new_y))
	}
	
	if (bart_machine$pred_type == "regression"){ #regression list
	  ytest_hat = predict(bart_machine, new_data, verbose = verbose, summarize_posterior_via = summarize_posterior_via)
		if (!is.null(model_quantile(bart_machine))){
			errors = bart_quantile_errors_cpp(as.numeric(new_y), ytest_hat, model_quantile(bart_machine))
			return(c(list(y_hat = ytest_hat), errors, list(e = new_y - ytest_hat)))
		}
		errors = bart_errors_cpp(as.numeric(new_y), ytest_hat, FALSE, 0.5)
		list(y_hat = ytest_hat, L1_err = errors$L1_err, L2_err = errors$L2_err, rmse = errors$rmse, e = new_y - ytest_hat)
	} else { ##classification list
	    if (!inherits(new_y, "factor")){
			stop("new_y must be a factor.")
		}
	    if (!all(levels(new_y) %in% bart_machine$y_levels)){
			stop("new_y has levels the model was not trained on: ", paste(setdiff(levels(new_y), bart_machine$y_levels), collapse = ", "), ". Drop those rows, then droplevels().", call. = FALSE)
		}
		
	    ptest_hat = predict(bart_machine, new_data, type = "prob", verbose = verbose)
	    ytest_labels = ptest_hat > ifelse(is.null(prob_rule_class), bart_machine$prob_rule_class, prob_rule_class)
	    ytest_hat = labels_to_y_levels(bart_machine, ytest_labels)
    
		errors = bart_errors_cpp(as.numeric(as.character(new_y) == bart_machine$y_levels[1]), ptest_hat, TRUE,
				if (is.null(prob_rule_class)) bart_machine$prob_rule_class else prob_rule_class)
		confusion_matrix = as.data.frame(confusion_matrix(errors$counts, bart_machine$y_levels))
		list(y_hat = ytest_hat, p_hat = ptest_hat, confusion_matrix = confusion_matrix)
	}
}

##get full set of samples from posterior distribution of f(x)
#' Get Full Posterior Distribution
#'
#' @description
#' Generates draws from posterior distribution of \eqn{\hat{f}(x)} for a specified set of observations.
#' @param bart_machine An object of class ``bartMachine''.
#' @param new_data A data frame containing observations at which draws from posterior distribution of \eqn{\hat{f}(x)} are to be obtained.
#' @param verbose If TRUE, prints preprocessing-related messages. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#'
#' @return
#' Returns a list with the following components:
#' %%  If it is a LIST, use
#'   \item{y_hat}{Posterior mean estimates. For regression, the estimates have the same units as the response. For classification, the estimates are probabilities.
#'     For a model of \code{log(y)} a warning says, as that of \code{\link{predict.bartMachine}}, if a few extreme draws rule some of these means; the draws are right.}
#'   \item{new_data}{The data frame with rows at which the posterior draws are to be generated. Column names should match that of the training data.}
#'   \item{y_hat_posterior_samples}{The full set of posterior samples of size \code{num_samples} for each observation. For regression, the estimates have the same units as the response. For classification, the estimates are probabilities.}
#' For a multiclass model (see \code{\link{bartMachine_multiclass}}), \code{y_hat} is an n x K matrix of the posterior means of the class probabilities
#' and \code{y_hat_posterior_samples} an n x \code{num_samples} x K array of their draws; the last dimension is named by the levels.
#' %% ...
#'
#' @seealso
#' \code{\link{calc_credible_intervals}}, \code{\link{calc_prediction_intervals}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' #Regression example
#' 
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' 
#' #get posterior distribution
#' posterior = bart_machine_get_posterior(bart_machine, X)
#' print(posterior$y_hat)
#' 
#' 
#' #Classification example
#' 
#' #get data and only use 2 factors
#' data(iris)
#' iris2 = iris[51:150,]
#' iris2$Species = factor(iris2$Species)
#' 
#' #build BART classification model
#' bart_machine = bartMachine(iris2[ ,1 : 4], iris2$Species)
#' 
#' #get posterior distribution
#' posterior = bart_machine_get_posterior(bart_machine, iris2[ ,1 : 4])
#' print(posterior$y_hat)
#' }
#' @export
bart_machine_get_posterior = function(bart_machine, new_data, verbose = getOption("bartMachine.verbose", TRUE)){
  # Validate arguments
  assert_class(bart_machine, "bartMachine")
  assert_data_frame(new_data)
  assert_flag(verbose)

	on.exit(forget_large_prediction_data())
	check_model(bart_machine, multiclass_ok = TRUE, soft_ok = TRUE)
	if (identical(bart_machine$pred_type, "multiclass")){
		return(multiclass_posterior(bart_machine, new_data, with_draws = TRUE))
	}
	new_data = prepare_prediction_data(bart_machine, new_data)
	if (models_log_response(bart_machine)){ #draws of E(y | x)
		draws = response_mean_draws(bart_machine, new_data)
		warn_of_unreliable_means(bart_unreliable_means_cpp(draws, as.integer(bart_machine_num_cores())), nrow(new_data))
		return(list(y_hat = bart_draws_mean_cpp(draws), X = new_data, y_hat_posterior_samples = draws))
	}
	y_hat_posterior_samples = posterior_draws(bart_machine, new_data)
	
	y_hat = posterior_mean(bart_machine, new_data) #as predict() gives it, which is the mean of the samples up to rounding
	
	list(y_hat = y_hat, X = new_data, y_hat_posterior_samples = y_hat_posterior_samples)
}

##compute credible intervals
#' Calculate Credible Intervals
#'
#' @description
#' Generates credible intervals for \eqn{\hat{f}(x)} for a specified set of observations.
#'
#' @details
#' For a quantile model (\code{quantile} of \code{\link{bartMachine}}) these are intervals for the quantile of the response, which are not automatically calibrated.
#'
#' This interval is the appropriate quantiles  based on the confidence level, \code{conf_level}, of the predictions
#' for each of the Gibbs samples post-burn in.
#' @param bart_machine An object of class ``bartMachine''.
#' @param new_data A data frame containing observations at which credible intervals for \eqn{\hat{f}(x)} are to be computed.
#' @param conf_level Confidence level for the credible intervals. The default is 95\%.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' Returns a matrix of the lower and upper bounds of the credible intervals for each observation in \code{new_data}, with
#' columns \code{ci_lower} and \code{ci_upper} (\code{ci_lower_bd} and \code{ci_upper_bd} in versions before 2.0).
#'
#' @seealso
#' \code{\link{calc_prediction_intervals}}, \code{\link{bart_machine_get_posterior}}, \code{\link{bartMachine_multiclass}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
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
#' bart_machine = bartMachine(X, y)
#' 
#' #get credible interval
#' cred_int = calc_credible_intervals(bart_machine, X)
#' print(head(cred_int))
#' }
#' @export
calc_credible_intervals = function(bart_machine, new_data, conf_level = 0.95, ...){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_data_frame(new_data)
  assert_number(conf_level, lower = 0, upper = 1)

	on.exit(forget_large_prediction_data())
	check_model(bart_machine, multiclass_ok = TRUE, soft_ok = TRUE)
	if (identical(bart_machine$pred_type, "multiclass")){
		return(credible_intervals_multiclass(bart_machine, new_data, conf_level))
	}
	new_data = prepare_prediction_data(bart_machine, new_data)
	intervals_of = function(draws, rows) bart_credible_intervals_cpp(draws, bart_machine$fit$forest, rows, as.double(conf_level), as.integer(bart_machine_num_cores()))
	intervals = if (is_soft(bart_machine)) soft_intervals(bart_machine, new_data, conf_level) else if (models_log_response(bart_machine)) summarize_response_mean(bart_machine, new_data, intervals_of, rbind) else
		#NULL if there are too many draws to keep: then the engine evaluates the trees for a few rows at a time
		intervals_of(posterior_draws(bart_machine, new_data, only_if_cacheable = TRUE), new_data)
	colnames(intervals) = c("ci_lower", "ci_upper")
	intervals
}

##compute prediction intervals
#' Calculate Prediction Intervals
#'
#' @description
#' Generates prediction intervals for \eqn{\hat{y}} for a specified set of observations.
#'
#' @details
#' Credible intervals (see \code{\link{calc_credible_intervals}}) are the appropriate quantiles of the prediction
#' for each of the Gibbs samples post-burn in. Prediction intervals also make use of the noise estimate at each Gibbs
#' sample and hence are wider. Given the \eqn{g}-th of the \eqn{G} Gibbs samples, a new response is \eqn{N(\hat{y}_g, \hat{\sigma}^2_g)}, so its posterior predictive
#' distribution is the equal mixture of these \eqn{G} normal distributions, and the ends of the interval are the quantiles of this mixture. They
#' are computed by inverting its distribution function, without random numbers. Quantile models have no prediction intervals: fit two of them, for the two
#' ends (see the section ``Quantile regression'' in \code{\link{bartMachine}}).
#'
#' Versions before 2.2.0 simulated instead, which they still do if \code{num_draws_per_row} is given: for each Gibbs sample, we record the \eqn{\hat{y}} estimate of the response and the
#' \eqn{\hat{\sigma^2}} estimate of the noise variance. We then sample \code{num_draws_per_row} times, each time from the normal distribution of a Gibbs sample
#' drawn at random, and take the quantiles of these numbers. With 1000 of them, the ends of a 95\% interval have a simulation error of about 2\% of its width.
#' @param bart_machine An object of class ``bartMachine''.
#' @param new_data A data frame containing observations at which prediction intervals for \eqn{\hat{y}} are to be computed.
#' @param conf_level Confidence level for the prediction intervals. The default is 95\%.
#' @param num_draws_per_row If given, the number of samples taken from the predictive distribution, whose quantiles are then used. The default is \code{NULL}: the
#'   exact quantiles.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' Returns a matrix of the lower and upper bounds of the prediction intervals for each observation in \code{new_data},
#' with columns \code{pi_lower} and \code{pi_upper} (\code{pi_lower_bd} and \code{pi_upper_bd} in versions before 2.0).
#'
#' @references
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#'
#' @seealso
#' \code{\link{calc_credible_intervals}}, \code{\link{bart_machine_get_posterior}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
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
#' bart_machine = bartMachine(X, y)
#' 
#' #get prediction interval
#' pred_int = calc_prediction_intervals(bart_machine, X)
#' print(head(pred_int))
#' }
#' @export
calc_prediction_intervals = function(bart_machine, new_data, conf_level = 0.95, num_draws_per_row = NULL, ...){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_data_frame(new_data)
  assert_number(conf_level, lower = 0, upper = 1)
  assert_int(num_draws_per_row, lower = 1, null.ok = TRUE)

	on.exit(forget_large_prediction_data())
	check_model(bart_machine, soft_ok = TRUE)
	
	if (bart_machine$pred_type != "regression"){
		stop("Prediction intervals are for regression models; for a classification model, calc_credible_intervals() gives intervals of the probabilities.", call. = FALSE)
	}
	stop_if_quantile(bart_machine, "calc_prediction_intervals()", "for an interval that contains a new y with probability 0.9, fit two models, with quantile = 0.05 and quantile = 0.95, and take their predictions.")
  
	new_data = prepare_prediction_data(bart_machine, new_data)
	if (!is.null(bart_machine$additions)){ #the noise variance can depend on the row: quantiles of the mixture computed in R
		intervals = additions_prediction_intervals(bart_machine, new_data, conf_level)
		colnames(intervals) = c("pi_lower", "pi_upper")
		return(if (models_log_response(bart_machine)) bart_exp_cpp(intervals) else intervals)
	}
	if (is_soft(bart_machine)){
		intervals = soft_intervals(bart_machine, new_data, conf_level, bart_machine$fit$kept_sigsqs, num_draws_per_row)
		colnames(intervals) = c("pi_lower", "pi_upper")
		return(intervals)
	}
	draws = posterior_draws(bart_machine, new_data, only_if_cacheable = TRUE)
	intervals = bart_prediction_intervals_cpp(draws, bart_machine$fit$forest, new_data, bart_machine$fit$kept_sigsqs, as.double(conf_level),
		if (is.null(num_draws_per_row)) 0L else as.integer(num_draws_per_row), bart_machine$engine_settings$seed, as.integer(bart_machine_num_cores()))
	colnames(intervals) = c("pi_lower", "pi_upper")
	if (models_log_response(bart_machine)) bart_exp_cpp(intervals) else intervals #quantiles, so exp of those of log(y)
}
