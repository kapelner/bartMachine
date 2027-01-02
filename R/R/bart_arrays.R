
#' Create an array of BART models for the same data.
#'
#' @description
#' If BART creates models that are variable,
#' running many on the same dataset and averaging is a good strategy.
#' This function is a convenience method for this procedure.
#' @param bart_machine An object of class ``bartMachine''. Not one with parts besides the trees of the mean (\code{linear_covariates}, \code{random_intercepts}, censoring,
#'   \code{heteroskedastic}, \code{nonparametric_errors}, an ordinal response), a quantile model or one with more than two classes: for these use more chains (\code{num_chains}).
#' @param R The number of replicated BART models in the array.
#'
#' @return
#' A \code{bartMachineArr} object which is just a list of the \code{R} bartMachine models.
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' #Regression example
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' bart_machine_arr = bartMachineArr(bart_machine)
#' 
#' #Classification example
#' data(iris)
#' iris2 = iris[51 : 150, ] #do not include the third type of flower for this example
#' iris2$Species = factor(iris2$Species)
#' bart_machine = bartMachine(iris2[ ,1:4], iris2$Species)
#' bart_machine_arr = bartMachineArr(bart_machine)
#' }
#' @export
bartMachineArr = function(bart_machine, R = 10){
  assert_class(bart_machine, "bartMachine")
  assert_count(R, positive = TRUE)
	check_model(bart_machine)
	need_training_data(bart_machine, "bartMachineArr()")
	stop_if_quantile(bart_machine, "bartMachineArr()")
	stop_if_sampler_additions(bart_machine, "bartMachineArr()") #the engine's replicates are plain models

	t0 = Sys.time()
	settings = refit_settings(bart_machine)
	fits = if (R == 1) list() else bart_replicates_cpp(training_predictors(bart_machine), engine_response(bart_machine), settings,
			prior_variance_settings(bart_machine), as.integer(R - 1), as.integer(bart_machine_num_cores()), FALSE)
	#a model like the given one but with other trees, without its in-sample statistics and (as it was not built from it) its seed
	settings["seed"] = list(NULL)
	copy = unclass(bart_machine)
	copy[c("y_hat_train", "p_hat_train", "residuals", "L1_err_train", "L2_err_train", "PseudoRsq", "rmse_train", "confusion_matrix",
		"misclassification_error", "seed")] = NULL
	copy$run_in_sample = FALSE
	copy$engine_settings = settings
	copy$num_chains = settings$num_chains
	copy$num_cores = bart_machine_num_cores()
	copy$time_to_build = Sys.time() - t0
	arr = c(list(bart_machine), lapply(fits, function(fit){
		fit$in_sample_mean = NULL
		fit$id = bart_fresh_id_cpp()
		copy$fit = fit
		structure(copy, class = class(bart_machine))
	}))
	class(arr) = "bartMachineArr"
	arr
}

#' Make a prediction on data using a BART array object
#'
#' @description
#' Makes a prediction on new data given an array of fitted BART model for
#' regression or classification. If BART creates models that are variable,
#' running many and averaging is a good strategy. It is well known that the
#' Gibbs sampler gets locked into local modes at times. This is a way
#' to average over many chains.
#' @param object An object of class ``bartMachineArr''.
#' @param new_data A data frame where each row is an observation to predict. The column names
#'   should be the same as the column names of the training data.
#' @param ... Not supported. Note that parameters \code{type} and \code{prob_rule_class} for
#'   \code{\link{predict.bartMachine}} are not supported.
#'
#' @return
#' If regression, a numeric vector of \code{y_hat}, the best guess as to the response. If classification and \code{type = ``prob''},
#' a numeric vector of \code{p_hat}, the best guess as to the probability of the response class being  the ''positive'' class. If classification and
#' \code{type = ''class''}, a character vector of the best guess of the response's class labels.
#' For models of \code{log(y)} a warning says, as that of \code{\link{predict.bartMachine}}, if a few extreme draws rule some of the averages.
#'
#' @seealso
#' \code{\link{predict.bartMachine}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' #Regression example
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' bart_machine_arr = bartMachineArr(bart_machine)
#' 
#' ##make predictions on the training data
#' y_hat = predict(bart_machine_arr, X)
#' 
#' #Classification example
#' data(iris)
#' iris2 = iris[51 : 150, ] #do not include the third type of flower for this example
#' iris2$Species = factor(iris2$Species)
#' bart_machine = bartMachine(iris2[ ,1:4], iris2$Species)
#' bart_machine_arr = bartMachineArr(bart_machine)
#' 
#' ##make probability predictions on the training data
#' p_hat = predict_bartMachineArr(bart_machine_arr, iris2[ ,1:4])
#' }
#' @export
predict_bartMachineArr = function(object, new_data, ...){
  #arrays made before 1.4.5 have the misspelled class "bartMarchineArr"
  assert(check_class(object, "bartMachineArr"), check_class(object, "bartMarchineArr"), combine = "or")
  assert_data_frame(new_data)

	for (bart_machine in object){
		check_model(bart_machine)
		stop_if_sampler_additions(bart_machine, "predict_bartMachineArr()") #an array made before 2.4.0
	}
	on.exit(forget_large_prediction_data())
	#the models were built from the same data, so they take new data in the same form
	new_data = prepare_prediction_data(object[[1]], new_data)
	if (models_log_response(object[[1]])){ #the average of the models' E(y | x)
		predicted = average_response_means(object, new_data)
		warn_of_unreliable_means(predicted$num_unreliable, nrow(new_data))
		return(predicted$y_hat)
	}
	bart_average_prediction_cpp(lapply(object, function(bart_machine) bart_machine$fit$forest), new_data, as.integer(bart_machine_num_cores()))
}

##private: the average of several models' posterior means of E(y | x) at prepared rows, for models of log(y), and how many of them a few draws rule, counted over the draws of
##all the models. For a few rows at a time, as the draws of all the models are held together
average_response_means = function(models, processed_data){
	n = nrow(processed_data)
	num_draws = sum(vapply(models, function(bart_machine) forest_num_samples(bart_machine$fit$forest), 0))
	rows_at_once = max(1, floor(MAX_CACHED_DRAWS / num_draws))
	y_hat = double(n)
	num_unreliable = 0L
	for (s in if (n > 0) seq(1, n, by = rows_at_once)){
		rows = s : min(s + rows_at_once - 1, n)
		draws = lapply(models, response_mean_draws, processed_data = processed_data[rows, , drop = FALSE])
		y_hat[rows] = bart_draws_mean_cpp(matrix(vapply(draws, bart_draws_mean_cpp, double(length(rows))), length(rows)))
		num_unreliable = num_unreliable + bart_unreliable_means_cpp(do.call(cbind, draws), as.integer(bart_machine_num_cores()))
	}
	list(y_hat = y_hat, num_unreliable = num_unreliable)
}
