##performs out-of-sample error estimation for a BART model
#' Estimate Out-of-sample Error with K-fold Cross validation
#'
#' @description
#' Builds a BART model using a specified set of arguments to \code{build_bart_machine} and estimates the out-of-sample performance by using k-fold cross validation.
#'
#' @details
#' For each fold, a new BART model is trained (using the same set of arguments) and its performance is evaluated on the holdout piece of that fold. For regression, the prior on the error variance of each fold's model is computed from the fold's training rows exactly as \code{build_bart_machine} would compute it for a model of those rows (see \code{s_sq_y}); a \code{sig_sq_est} passed in \code{...} is used as given by every fold's model. Every fold's model gets the \code{interaction_constraints} and \code{num_chains} passed in \code{...}; for regression, when \code{num_chains} is not set each fold's model has one chain.
#' @param X Data frame of predictors. Factors are automatically converted to dummies internally.
#' @param y Vector of response variable. If \code{y} is \code{numeric} or \code{integer}, a BART model for regression is built. If \code{y} is a factor with two levels, a BART model for classification is built.
#' @param k_folds Number of folds to cross-validate over. This argument is ignored if \code{folds_vec} is non-null.
#'   Name it whenever the prior's \code{k} is passed in \code{...}: otherwise R would match \code{k} to \code{k_folds},
#'   so \code{k_fold_cv} stops with an error when \code{k} is given without \code{k_folds}.
#' @param folds_vec An integer vector of indices specifying which fold each observation belongs to.
#' @param verbose Prints information about progress of the algorithm to the screen.
#' @param \dots Additional arguments to be passed to \code{build_bart_machine}.
#'
#' @return
#' For regression models, a list with the following components is returned:
#'   \item{y_hat}{Predictions for the observations computed on the fold for which the observation was omitted from the training set.}
#'   \item{L1_err}{Aggregate L1 error across the folds.}
#'   \item{L2_err}{Aggregate L1 error across the folds.}
#'   \item{rmse}{Aggregate RMSE across the folds.}
#'   \item{folds}{Vector of indices specifying which fold each observation belonged to.}
#' 
#' For classification models, a list with the following components is returned:
#' 
#'   \item{y_hat}{Class predictions for the observations computed on the fold for which the observation was omitted from the training set.}
#'     \item{p_hat}{Probability estimates for the observations computed on the fold for which the observation was omitted from the training set.}
#'   \item{confusion_matrix}{Aggregate confusion matrix across the folds.}
#'     \item{misclassification_error}{Total misclassification error across the folds (rounded to three decimals).}
#'     \item{brier_score}{Mean squared difference between the out-of-fold probability and the indicator of the level it is the probability of (the Brier score). That level is the first level of \code{y}, or \code{"1"} when the levels of \code{y} are 0 and 1, as in \code{\link{predict.bartMachine}}.}
#'     \item{log_loss}{Mean negative log-likelihood of the observed levels under the out-of-fold probabilities, with the probabilities clipped to [1e-15, 1 - 1e-15].}
#'     \item{folds}{Vector of indices specifying which fold each observation belonged to.}
#'
#' @seealso
#' \code{\link{bartMachine}}
#'
#' @author
#' Adam Kapelner and Justin Bleich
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
#' #evaluate default BART on 5 folds
#' k_fold_val = k_fold_cv(X, y)
#' print(k_fold_val$rmse)
#' }
#' @export
k_fold_cv = function(X, y, k_folds = 5, folds_vec = NULL, verbose = FALSE, ...){
  # R matches "k = " partially to k_folds unless k_folds is named, so k_fold_cv(X, y, k = 3) would silently set the
  # number of folds instead of the prior's k: refuse it rather than guess which was meant
  call_arg_names = names(sys.call())
  if ("k" %in% call_arg_names && !("k_folds" %in% call_arg_names)){
    stop("\"k\" was given without \"k_folds\", so R would take it as the number of folds (partial matching), not the prior's k. Name both, e.g. k_fold_cv(X, y, k_folds = 5, k = 2).")
  }
  # Validate arguments
  assert_data_frame(X)
  assert_atomic_vector(y)
  assert_number(k_folds, lower = 2) # Inf is allowed as it is > 2, but wait assert_number(Inf) works.
  assert_integerish(folds_vec, null.ok = TRUE)
  assert_flag(verbose)

	#we cannot afford the time sink of serialization during the grid search, so shut it off manually
	args = drop_num_rand_samps_in_library(list(...))
	args$serialize = FALSE
	#the fold models (built internally below) all get these arguments: warn about settings bartMachine >= 2.0 ignores once, here
	warn_settings_ignored_from_2_0_0(args)

	
	if (!inherits(X, "data.frame")){
		stop("The training data X must be a data frame.")
	}
	if (!(class(y) %in% c("numeric", "integer", "factor"))){
		stop("Your response must be either numeric, an integer or a factor with two levels.\n")
	}	
    if (!is.null(folds_vec) & !inherits(folds_vec, "integer")){
	  stop("folds_vec must be an a vector of integers specifying the indexes of each folds.")  
    }
	
	y_levels = levels(y)
	if (inherits(y, "numeric") || inherits(y, "integer")){ #if y is numeric, then it's a regression problem
		pred_type = "regression"
	} else if (inherits(y, "factor") & length(y_levels) == 2){ #if y is a factor and and binary, then it's a classification problem
		pred_type = "classification"
	}
	
	n = nrow(X)
	Xpreprocess = pre_process_training_data(X)$data
	
	p = ncol(Xpreprocess)
	
	#set up k folds
    if (is.null(folds_vec)){ ##if folds were not pre-set:
	  	if (k_folds == Inf){ #leave-one-out
	  		k_folds = n
	  	}
	  	
	  	if (k_folds <= 1 || k_folds > n){
	  		stop("The number of folds must be at least 2 and less than or equal to n, use \"Inf\" for leave one out")
	  	}
		
	  	temp = rnorm(n)
		
	  	folds_vec = cut(temp, breaks = quantile(temp, seq(0, 1, length.out = k_folds + 1)), 
  	                include.lowest= T, labels = F)
    } else {
    	k_folds = length(unique(folds_vec)) ##otherwise we know the folds, so just get k
    }	

	if (pred_type == "regression"){
		L1_err = 0
		L2_err = 0
		yhat_cv = numeric(n) ##store cv
	} else {
    phat_cv = numeric(n)
    yhat_cv = factor(n, levels = y_levels)
		confusion_matrix = matrix(0, nrow = 3, ncol = 3)
		rownames(confusion_matrix) = c(paste("actual", y_levels), "use errors")
		colnames(confusion_matrix) = c(paste("predicted", y_levels), "model errors")
	}

	Xy = data.frame(Xpreprocess, y) ##set up data

	if (pred_type == "regression") {
		# Java path: builds all k fold models in parallel, returns out-of-fold predictions. The template model of all the
		# rows only hands its data (after build_bart_machine's preprocessing) and settings to the fold builds, so it is
		# set up without its Gibbs sampling (which the fold builds never read and which used to double the run time)
		bart_machine_template = as_internal_build(do.call(build_bart_machine_without_gibbs_sampling, c(list(
				X = as.data.frame(Xpreprocess[, 1 : p, drop = FALSE]),
				y = as.numeric(y),
				run_in_sample = FALSE,
				verbose = FALSE), args)))
		#the prior on the error variance of each fold model is computed exactly as build_bart_machine computes it for a
		#model of the fold's training rows (by default from the MSE of an OLS fit to them, see s_sq_y); a sig_sq_est
		#given in ... is used as given by every fold model, as by the model built on all the data
		fold_sample_var_ys = fold_sample_var_y_estimates(bart_machine_template, folds_vec, k_folds)
		yhat_cv = bart_java_call(.jcall(bart_machine_template$java_bart_machine, "[D", "runKFoldCV",
				.jarray(as.integer(folds_vec)), as.integer(k_folds), .jarray(as.numeric(fold_sample_var_ys))),
				"running the cross-validation")
		y_num = as.numeric(y)
		L1_err = sum(abs(y_num - yhat_cv))
		L2_err = sum((y_num - yhat_cv)^2)
		list(y_hat = yhat_cv, L1_err = L1_err, L2_err = L2_err, rmse = sqrt(L2_err / n),
				PseudoRsq = 1 - L2_err / sum((y_num - mean(y_num))^2), folds = folds_vec)
	} else {
	for (k in 1 : k_folds){
		if (verbose){
			cat(".")
		}

	    test_idx = which(folds_vec == k)
		test_data_k = Xy[test_idx, ]
		training_data_k = Xy[-test_idx, ]

   		#build bart object
		bart_machine_cv = as_internal_build(do.call(build_bart_machine, c(list(
							X = training_data_k[, 1 : p, drop = FALSE],
							y = training_data_k[, (p + 1)],
							run_in_sample = FALSE,
							verbose = verbose), args)))
		predict_obj = bart_predict_for_test_data(
			bart_machine_cv,
			test_data_k[, 1 : p, drop = FALSE],
			test_data_k[, (p + 1)],
			verbose = verbose
		)

		#tabulate errors
        phat_cv[test_idx] = predict_obj$p_hat
		#the level p_hat is the probability of: the model's first level, which is "1" when y's levels are 0 and 1
		#(build_bart_machine puts "1" first), not necessarily levels(y)[1]
		phat_level = bart_machine_cv$y_levels[1]
        yhat_cv[test_idx] = predict_obj$y_hat
		tab = table(factor(test_data_k$y, levels = y_levels), factor(predict_obj$y_hat, levels = y_levels))
		confusion_matrix[1 : 2, 1 : 2] = confusion_matrix[1 : 2, 1 : 2] + tab
	}
	if (verbose){
		cat("\n")
	}
	#calculate the rest of the confusion matrix and return it plus the errors
	confusion_matrix[3, 1] = round(confusion_matrix[2, 1] / (confusion_matrix[1, 1] + confusion_matrix[2, 1]), 3)
	confusion_matrix[3, 2] = round(confusion_matrix[1, 2] / (confusion_matrix[1, 2] + confusion_matrix[2, 2]), 3)
	confusion_matrix[1, 3] = round(confusion_matrix[1, 2] / (confusion_matrix[1, 1] + confusion_matrix[1, 2]), 3)
	confusion_matrix[2, 3] = round(confusion_matrix[2, 1] / (confusion_matrix[2, 1] + confusion_matrix[2, 2]), 3)
	confusion_matrix[3, 3] = round((confusion_matrix[1, 2] + confusion_matrix[2, 1]) / sum(confusion_matrix[1 : 2, 1 : 2]), 3)
	#proper scoring rules on the out-of-fold probabilities: phat_cv is the probability of phat_level
	is_first_level = as.numeric(y == phat_level)
	phat_clipped = pmin(pmax(phat_cv, 1e-15), 1 - 1e-15)
	brier_score = mean((phat_cv - is_first_level)^2)
	log_loss = -mean(is_first_level * log(phat_clipped) + (1 - is_first_level) * log(1 - phat_clipped))
	list(y_hat = yhat_cv, phat = phat_cv, confusion_matrix = confusion_matrix, misclassification_error = confusion_matrix[3, 3],
		brier_score = brier_score, log_loss = log_loss, folds = folds_vec)
	}
	
}

##private: for k_fold_cv, the estimate of sigma^2 (on the transformed scale of y) for the prior of each fold model of a
##regression, computed on the fold's training rows of the model matrix that the fold models train on, with the
##s_sq_y / sig_sq_est / impute_missingness_with_x_j_bar_for_lm settings of bart_machine (built on all the rows)
fold_sample_var_y_estimates = function(bart_machine, folds_vec, k_folds){
	model_matrix = bart_machine$model_matrix_training_data
	X_for_lm = model_matrix[, 1 : (ncol(model_matrix) - 1), drop = FALSE]
	y = as.numeric(bart_machine$y)
	sig_sq_est = if (isTRUE(bart_machine$sig_sq_est_given)) bart_machine$sig_sq_est else NULL
	vapply(seq_len(k_folds), function(fold){
		train_idx = which(folds_vec != fold)
		estimate_sample_var_y(X_for_lm[train_idx, , drop = FALSE], y[train_idx], bart_machine$s_sq_y, sig_sq_est,
				bart_machine$impute_missingness_with_x_j_bar_for_lm)$sample_var_y
	}, numeric(1))
}
