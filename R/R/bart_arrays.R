
#' Create an array of BART models for the same data.
#'
#' @description
#' If BART creates models that are variable,
#' running many on the same dataset and averaging is a good strategy.
#' This function is a convenience method for this procedure.
#' @param bart_machine An object of class ``bartMachine''.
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
	if (copy$num_burn_in != settings$num_burn_in){ #a model made by bart_machine_update() has a shorter one, as it started from another model's trees
		copy$num_burn_in = settings$num_burn_in
		copy$num_gibbs = copy$num_burn_in + copy$num_iterations_after_burn_in
	}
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
	}
	#the models were built from the same data, so they take new data in the same form
	new_data = prepare_prediction_data(object[[1]], new_data)
	if (models_log_response(object[[1]])){ #the average of the models' E(y | x)
		return(bart_draws_mean_cpp(vapply(object, posterior_mean, double(nrow(new_data)), new_data = new_data) |> matrix(nrow(new_data))))
	}
	bart_average_prediction_cpp(lapply(object, function(bart_machine) bart_machine$fit$forest), new_data, as.integer(bart_machine_num_cores()))
}
